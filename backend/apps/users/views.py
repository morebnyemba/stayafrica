from rest_framework import viewsets, status
from rest_framework.decorators import action
from rest_framework.response import Response
from rest_framework.permissions import AllowAny, IsAuthenticated, IsAdminUser
from rest_framework_simplejwt.views import TokenObtainPairView, TokenRefreshView
from apps.users.throttles import LoginRateThrottle, AnonLoginRateThrottle
from django.contrib.auth.password_validation import validate_password
from django.core.exceptions import ValidationError
from django.db import transaction
from apps.users.models import User, UserPreference, UserPropertyInteraction
from apps.users.serializers import (
    UserSerializer,
    UserProfileSerializer,
    CustomTokenObtainPairSerializer,
    issue_token_pair,
    UserPreferenceSerializer,
    UserPropertyInteractionSerializer
)
from utils.decorators import api_ratelimit, log_action
from utils.helpers import sanitize_input
from services.audit_logger import AuditLoggerService
from apps.users import email_tokens
from apps.users.authentication import revoke_all_sessions
import logging
import threading

logger = logging.getLogger(__name__)


def dispatch_auth_email(fn_name, *args, **kwargs):
    """
    Send a transactional auth email without blocking the request.

    Auth emails are latency-sensitive and must not depend on Celery workers
    being up, so the default path sends from a short-lived thread after the
    transaction commits; if SMTP fails there, the Celery task (with retries)
    takes over. Sending off-request also keeps response times identical for
    known and unknown emails, closing a timing-based enumeration channel.

    settings.AUTH_EMAIL_DELIVERY: 'thread' (default) | 'celery' | 'sync'.
    """
    from django.conf import settings
    from tasks import email_tasks

    mode = getattr(settings, 'AUTH_EMAIL_DELIVERY', 'thread')
    sync_fn = getattr(email_tasks, f'deliver_{fn_name}')
    task = getattr(email_tasks, f'send_{fn_name}', None)

    def _enqueue():
        if task is None:
            logger.error("No Celery task for %s", fn_name)
            return
        try:
            task.delay(*args, **kwargs)
        except Exception as exc:
            logger.error("Could not queue %s: %s", fn_name, exc)

    def _run():
        try:
            sync_fn(*args, **kwargs)
        except Exception as exc:
            logger.warning("Inline %s failed (%s); handing off to Celery", fn_name, exc)
            _enqueue()

    if mode == 'sync':
        transaction.on_commit(_run)
    elif mode == 'celery':
        transaction.on_commit(_enqueue)
    else:
        transaction.on_commit(lambda: threading.Thread(target=_run, daemon=True).start())


def _mark_verified(user, action='email_verified'):
    from django.contrib.contenttypes.models import ContentType
    with transaction.atomic():
        user.is_verified = True
        user.save(update_fields=['is_verified'])
        AuditLoggerService.log_action(
            user=user,
            action=action,
            content_type=ContentType.objects.get_for_model(User),
            object_id=user.id,
            changes={'is_verified': True},
        )
    logger.info("Email verified for user %s", user.id)


def _verified_response(user):
    """Successful verification; includes fresh tokens so JWT claims carry is_verified."""
    token_pair = issue_token_pair(user)
    return Response({
        'status': 'Email verified successfully',
        'message': 'Your email has been verified.',
        'access': token_pair['access'],
        'refresh': token_pair['refresh'],
    })


INVALID_CODE_ERROR = 'That code is invalid or has expired. Request a new one and try again.'

class CustomTokenObtainPairView(TokenObtainPairView):
    serializer_class = CustomTokenObtainPairSerializer
    throttle_classes = [LoginRateThrottle, AnonLoginRateThrottle]


def _mutable_data(request):
    """Return a plain, mutable dict copy of request.data (QueryDicts are immutable)."""
    data = request.data
    if hasattr(data, 'dict'):
        # QueryDict (form / multipart): keep files, flatten single values.
        copied = data.copy()
        return copied
    return dict(data)


class UserViewSet(viewsets.ModelViewSet):
    queryset = User.objects.all()
    serializer_class = UserSerializer
    permission_classes = [IsAuthenticated]
    lookup_value_regex = r'\d+'  # Only match numeric IDs, so /users/verification/ won't conflict

    def get_queryset(self):
        user = self.request.user
        if user.is_authenticated and user.is_staff:
            return User.objects.all()
        if user.is_authenticated:
            # Regular users can only ever see / modify themselves.
            return User.objects.filter(pk=user.pk)
        return User.objects.none()

    def get_serializer_class(self):
        user = self.request.user
        if self.action in ('retrieve', 'update', 'partial_update') and not (
            user.is_authenticated and user.is_staff
        ):
            return UserProfileSerializer
        return super().get_serializer_class()

    def get_permissions(self):
        if self.action in ['create', 'register']:
            return [AllowAny()]
        if self.action in ['list', 'destroy']:
            return [IsAdminUser()]
        return super().get_permissions()

    def get_throttles(self):
        if self.action in (
            'register', 'request_password_reset', 'confirm_password_reset',
            'verify_email', 'resend_verification', 'verify_account',
        ):
            return [AnonLoginRateThrottle()]
        return super().get_throttles()

    def create(self, request, *args, **kwargs):
        # Staff create users from the admin dashboard; everybody else goes
        # through the same validated path as /users/register/.
        if request.user.is_authenticated and request.user.is_staff:
            return super().create(request, *args, **kwargs)
        return self.register(request)
    
    @action(detail=False, methods=['get', 'put', 'patch'], permission_classes=[IsAuthenticated])
    def profile(self, request):
        """Get or update current user profile"""
        user = request.user
        
        if request.method == 'GET':
            serializer = UserProfileSerializer(user)
            return Response(serializer.data)
        
        try:
            # Sanitize text inputs (copy first: request.data may be immutable)
            data = _mutable_data(request)
            for field in ('bio', 'first_name', 'last_name'):
                if field in data and isinstance(data[field], str):
                    data[field] = sanitize_input(data[field])

            serializer = UserProfileSerializer(user, data=data, partial=True)
            if serializer.is_valid():
                with transaction.atomic():
                    updated_user = serializer.save()
                    
                    # Log the action
                    from django.contrib.contenttypes.models import ContentType
                    content_type = ContentType.objects.get_for_model(User)
                    AuditLoggerService.log_action(
                        user=user,
                        action='update',
                        content_type=content_type,
                        object_id=user.id,
                        changes={'fields_updated': list(request.data.keys())}
                    )
                
                logger.info(f"User profile updated: {user.id}")
                return Response(serializer.data)
            
            logger.error(f"Profile update validation failed for user {user.id}: {serializer.errors}")
            return Response(serializer.errors, status=status.HTTP_400_BAD_REQUEST)
        except Exception as e:
            logger.error(f"Error updating profile for user {user.id}: {str(e)}", exc_info=True)
            return Response(
                {'error': 'Failed to update profile. Please check your input and try again.'},
                status=status.HTTP_500_INTERNAL_SERVER_ERROR
            )
    
    @action(detail=False, methods=['post'], permission_classes=[IsAuthenticated])
    @log_action('change_password')
    def change_password(self, request):
        """Change password with validation"""
        user = request.user
        old_password = request.data.get('old_password')
        new_password = request.data.get('new_password')
        
        if not old_password or not new_password:
            return Response(
                {'error': 'old_password and new_password are required'},
                status=status.HTTP_400_BAD_REQUEST
            )
        
        if not user.check_password(old_password):
            logger.warning(f"Failed password change attempt for user {user.id}")
            return Response(
                {'old_password': 'Wrong password.'},
                status=status.HTTP_400_BAD_REQUEST
            )
        
        # Validate new password strength
        try:
            validate_password(new_password, user)
        except ValidationError as e:
            return Response(
                {'new_password': list(e.messages)},
                status=status.HTTP_400_BAD_REQUEST
            )
        
        with transaction.atomic():
            user.set_password(new_password)
            user.save()
            
            # Log the action
            AuditLoggerService.log_action(
                user=user,
                action='change_password',
                model=User,
                object_id=user.id,
                changes={'action': 'password_changed'}
            )
        
        logger.info(f"Password changed for user {user.id}")
        # Sign out every other device, then hand this one a fresh session.
        revoke_all_sessions(user)
        token_pair = issue_token_pair(user)
        dispatch_auth_email('password_changed_email', user.id, method='change')
        return Response({
            'status': 'password changed successfully',
            'access': token_pair['access'],
            'refresh': token_pair['refresh'],
        })
    
    @action(detail=False, methods=['post'], permission_classes=[AllowAny])
    @log_action('register_user')
    def register(self, request):
        """Register new user with validation"""
        data = _mutable_data(request)
        if isinstance(data.get('email'), str):
            data['email'] = data['email'].lower().strip()
        for field in ('username', 'first_name', 'last_name'):
            if isinstance(data.get(field), str):
                data[field] = sanitize_input(data[field])
        # Self-service sign-up defaults to a guest account.
        if not data.get('role'):
            data['role'] = 'guest'

        serializer = UserSerializer(data=data, context=self.get_serializer_context())
        if not serializer.is_valid():
            return Response(serializer.errors, status=status.HTTP_400_BAD_REQUEST)

        # Validate password strength (with the user's own details so the
        # similarity validator can reject e.g. "john.smith2024").
        password = data.get('password')
        try:
            validate_password(
                password,
                User(
                    email=serializer.validated_data.get('email', ''),
                    first_name=serializer.validated_data.get('first_name', ''),
                    last_name=serializer.validated_data.get('last_name', ''),
                ),
            )
        except ValidationError as e:
            return Response(
                {'password': list(e.messages)},
                status=status.HTTP_400_BAD_REQUEST
            )

        try:
            with transaction.atomic():
                user = serializer.save()
                
                # Sent only once the user row is committed.
                if not user.is_verified:
                    email_tokens.acquire_resend_slot(user)
                    dispatch_auth_email(
                        'verification_email',
                        user.id,
                        frontend_url=email_tokens.trusted_frontend_url(request),
                    )
                
                # Log the action
                from django.contrib.contenttypes.models import ContentType
                content_type = ContentType.objects.get_for_model(User)
                AuditLoggerService.log_action(
                    user=user,
                    action='register',
                    content_type=content_type,
                    object_id=user.id,
                    changes={'email': user.email, 'role': user.role}
                )
        except Exception as e:
            # Catch IntegrityError for duplicate email/username
            error_str = str(e).lower()
            if 'email' in error_str or 'unique' in error_str:
                return Response(
                    {'email': ['An account with this email already exists.']},
                    status=status.HTTP_400_BAD_REQUEST
                )
            logger.error(f"Registration error: {e}", exc_info=True)
            return Response(
                {'detail': 'Registration failed. Please try again.'},
                status=status.HTTP_500_INTERNAL_SERVER_ERROR
            )
        
        logger.info(f"New user registered: {user.email}")
        
        # Generate JWT tokens for auto-login after registration
        token_pair = issue_token_pair(user)
        
        profile_data = UserProfileSerializer(user).data
        # User fields stay at top level for backwards compatibility with
        # older app builds; newer clients read `user`.
        response_data = dict(profile_data)
        response_data['user'] = profile_data
        response_data['access'] = token_pair['access']
        response_data['refresh'] = token_pair['refresh']

        return Response(response_data, status=status.HTTP_201_CREATED)
    
    @action(detail=False, methods=['post'], permission_classes=[AllowAny])
    def request_password_reset(self, request):
        """
        Request a password reset email.
        Always returns the same response (and does no slow work inline) so the
        endpoint cannot be used to discover which emails have accounts.
        """
        email = str(request.data.get('email', '')).lower().strip()
        if not email:
            return Response({'error': 'Email is required'}, status=status.HTTP_400_BAD_REQUEST)

        user = User.objects.filter(email__iexact=email, is_active=True).first()
        if user:
            dispatch_auth_email(
                'password_reset_email',
                user.id,
                email_tokens.make_password_reset_token(user),
                frontend_url=email_tokens.trusted_frontend_url(request),
            )
            logger.info("Password reset requested for user %s", user.id)
        else:
            logger.info("Password reset requested for unknown email")

        return Response({'status': 'If the email exists, a password reset link has been sent'})

    @action(detail=False, methods=['post'], permission_classes=[AllowAny])
    def confirm_password_reset(self, request):
        """Confirm password reset using the single-use token from the email."""
        token = str(request.data.get('token', '')).strip()
        new_password = request.data.get('new_password', '')
        confirm_password = request.data.get('confirm_password', '')

        if not token or not new_password:
            return Response(
                {'error': 'token and new_password are required'},
                status=status.HTTP_400_BAD_REQUEST
            )
        if confirm_password and new_password != confirm_password:
            return Response(
                {'confirm_password': ['Passwords do not match']},
                status=status.HTTP_400_BAD_REQUEST
            )

        user = email_tokens.resolve_password_reset_token(token)
        if not user:
            return Response(
                {'error': 'This reset link has expired or has already been used. Please request a new one.'},
                status=status.HTTP_400_BAD_REQUEST
            )

        try:
            validate_password(new_password, user)
        except ValidationError as e:
            return Response({'new_password': list(e.messages)}, status=status.HTTP_400_BAD_REQUEST)

        with transaction.atomic():
            user.set_password(new_password)
            update_fields = ['password']
            # Following the emailed link proves control of the inbox.
            if not user.is_verified:
                user.is_verified = True
                update_fields.append('is_verified')
            user.save(update_fields=update_fields)

            AuditLoggerService.log_action(
                user=user,
                action='password_reset',
                model=User,
                object_id=user.id,
                changes={'action': 'password_reset_completed'}
            )
            dispatch_auth_email('password_changed_email', user.id, method='reset')

        # Whoever knew the old password may hold live tokens: revoke them all.
        revoke_all_sessions(user)
        logger.info("Password reset completed for user %s", user.id)
        return Response({'status': 'Password has been reset successfully'})

    @action(detail=False, methods=['post'], permission_classes=[AllowAny])
    def verify_email(self, request):
        """
        Verify an email address. Accepts either:
          * {"user_hash": <uidb64>, "token": <token>}  - the link in the email
          * {"email": ..., "code": "123456"}           - the 6-digit code
        """
        user_hash = request.data.get('user_hash')
        token = request.data.get('token')
        email = str(request.data.get('email') or '').lower().strip()
        code = request.data.get('code')

        if user_hash and token:
            user = email_tokens.resolve_email_verification_token(user_hash, token)
            if user is None:
                user = self._legacy_verification_user(user_hash, token)
            if user is None:
                # A link for an account that is already verified is not an error
                # worth alarming the user over.
                pk = email_tokens.decode_uid(user_hash)
                existing = User.objects.filter(pk=pk).first() if pk and str(pk).isdigit() else None
                if existing and existing.is_verified:
                    return Response({'status': 'Account already verified'})
                return Response(
                    {'error': 'This verification link has expired or is invalid. Please request a new one.'},
                    status=status.HTTP_400_BAD_REQUEST
                )
        elif email and code:
            user = User.objects.filter(email__iexact=email).first()
            if user and user.is_verified:
                return Response({'status': 'Account already verified'})
            if not user or not email_tokens.check_verification_code(user, code):
                return Response({'code': [INVALID_CODE_ERROR]}, status=status.HTTP_400_BAD_REQUEST)
        else:
            return Response(
                {'error': 'Provide either user_hash and token, or email and code.'},
                status=status.HTTP_400_BAD_REQUEST
            )

        if user.is_verified:
            return Response({'status': 'Account already verified'})
        _mark_verified(user)
        return _verified_response(user)

    @staticmethod
    def _legacy_verification_user(user_hash, token):
        """Accept links issued by the previous cache-based scheme until they expire (24h)."""
        from django.core.cache import cache
        stored = cache.get(f'verify_{user_hash}')
        if not stored or not isinstance(stored, dict):
            return None
        from django.utils.crypto import constant_time_compare
        if not constant_time_compare(str(stored.get('token', '')), str(token)):
            return None
        user = User.objects.filter(id=stored.get('user_id')).first()
        if user and email_tokens.legacy_user_hash(user) == user_hash:
            cache.delete(f'verify_{user_hash}')
            return user
        return None

    @action(detail=False, methods=['post'], permission_classes=[AllowAny])
    def resend_verification(self, request):
        """
        Resend the verification email.
        Authenticated: sends to the current user. Anonymous: {"email": ...},
        always answered generically so it cannot be used to probe accounts.
        """
        generic = Response({
            'status': 'Verification email sent',
            'message': 'If that account needs verifying, a new email is on its way.',
        })
        if request.user.is_authenticated:
            user = request.user
        else:
            email = str(request.data.get('email') or '').lower().strip()
            if not email:
                return Response({'error': 'Email is required'}, status=status.HTTP_400_BAD_REQUEST)
            user = User.objects.filter(email__iexact=email, is_active=True).first()
            if not user:
                return generic

        if user.is_verified:
            if request.user.is_authenticated:
                return Response({'status': 'Account already verified'})
            return generic

        if not email_tokens.acquire_resend_slot(user):
            if not request.user.is_authenticated:
                return generic
            return Response(
                {'error': f'Please wait {email_tokens.RESEND_COOLDOWN_SECONDS} seconds before requesting another email.'},
                status=status.HTTP_429_TOO_MANY_REQUESTS
            )

        dispatch_auth_email(
            'verification_email',
            user.id,
            frontend_url=email_tokens.trusted_frontend_url(request),
        )
        logger.info("Verification email resent for user %s", user.id)
        if request.user.is_authenticated:
            return Response({
                'status': 'Verification email sent',
                'message': 'Please check your email for a new code and verification link.',
            })
        return generic

    @action(detail=False, methods=['post'], permission_classes=[IsAuthenticated])
    def verify_account(self, request):
        """Verify the signed-in user with the 6-digit code from their email."""
        user = request.user
        if user.is_verified:
            return Response({'status': 'Account already verified'})

        code = request.data.get('code') or request.data.get('token')
        if not code or not email_tokens.check_verification_code(user, code):
            return Response({'code': [INVALID_CODE_ERROR]}, status=status.HTTP_400_BAD_REQUEST)

        _mark_verified(user)
        return _verified_response(user)

    @action(detail=False, methods=['post'], permission_classes=[IsAuthenticated])
    def logout_all(self, request):
        """Sign out of every device, including this one."""
        revoke_all_sessions(request.user)
        AuditLoggerService.log_action(
            user=request.user,
            action='logout_all',
            model=User,
            object_id=request.user.id,
            changes={'action': 'all_sessions_revoked'},
        )
        logger.info("All sessions revoked for user %s", request.user.id)
        return Response({'status': 'Signed out of all devices'})

    @action(detail=False, methods=['post'], permission_classes=[IsAuthenticated])
    def refresh_session(self, request):
        """Issue fresh tokens so middleware-visible claims match the current user record."""
        user = request.user

        token_pair = issue_token_pair(user)
        profile = UserProfileSerializer(user).data

        return Response({
            'status': 'session_refreshed',
            'user': profile,
            'access': token_pair['access'],
            'refresh': token_pair['refresh'],
        }, status=status.HTTP_200_OK)

    @action(detail=True, methods=['get'], permission_classes=[IsAuthenticated])
    def preferences(self, request, pk=None):
        """Admin or Self action to get a user's preferences"""
        user = self.get_object()
        if request.user != user and not request.user.is_staff:
            return Response(
                {'error': 'You do not have permission to view these preferences.'},
                status=status.HTTP_403_FORBIDDEN
            )
            
        prefs, _ = UserPreference.objects.get_or_create(user=user)
        serializer = UserPreferenceSerializer(prefs)
        return Response(serializer.data)

    @action(detail=False, methods=['post'], permission_classes=[IsAuthenticated])
    @log_action('upgrade_to_host')
    def upgrade_to_host(self, request):
        """Allow an authenticated guest to become a host and issue fresh tokens."""
        user = request.user

        if user.role == 'host':
            return Response({'status': 'already_host', 'role': user.role})

        with transaction.atomic():
            user.role = 'host'
            user.save(update_fields=['role'])

            AuditLoggerService.log_action(
                user=user,
                action='upgrade_role',
                model=User,
                object_id=user.id,
                changes={'role': 'host'}
            )

        # Issue fresh tokens so the new role claim is reflected immediately
        token_pair = issue_token_pair(user)

        profile = UserProfileSerializer(user).data

        return Response({
            'status': 'upgraded',
            'user': profile,
            'access': token_pair['access'],
            'refresh': token_pair['refresh'],
        }, status=status.HTTP_200_OK)

    @action(detail=False, methods=['post'], permission_classes=[IsAuthenticated])
    @log_action('switch_profile')
    def switch_profile(self, request):
        """Switch active profile between 'guest' and 'host' mode.
        Only users with role='host' or role='admin' can switch to host mode.
        """
        user = request.user
        target_profile = request.data.get('profile')

        if target_profile not in ['guest', 'host']:
            return Response(
                {'error': "Invalid profile. Must be 'guest' or 'host'."},
                status=status.HTTP_400_BAD_REQUEST
            )

        # Security check: Only actual hosts/admins can activate host mode
        if target_profile == 'host' and user.role not in ['host', 'admin']:
            return Response(
                {'error': 'You must be a registered host to switch to host mode. Please upgrade your account first.'},
                status=status.HTTP_403_FORBIDDEN
            )

        if user.active_profile == target_profile:
            return Response({'status': 'already_in_mode', 'active_profile': user.active_profile})

        with transaction.atomic():
            user.active_profile = target_profile
            user.save(update_fields=['active_profile'])

            AuditLoggerService.log_action(
                user=user,
                action='switch_profile',
                model=User,
                object_id=user.id,
                changes={'active_profile': target_profile}
            )

        # Issue fresh tokens so the new active_profile claim is reflected immediately
        token_pair = issue_token_pair(user)

        profile = UserProfileSerializer(user).data

        logger.info(f"User {user.id} switched active_profile to {target_profile}")
        return Response({
            'status': 'switched',
            'active_profile': target_profile,
            'user': profile,
            'access': token_pair['access'],
            'refresh': token_pair['refresh'],
        }, status=status.HTTP_200_OK)

    @action(detail=True, methods=['post'], permission_classes=[IsAdminUser])
    def verify(self, request, pk=None):
        """Admin action to verify a user's identity/email."""
        user = self.get_object()
        user.is_verified = True
        user.save()
        
        # Log the action
        from services.audit_logger import AuditLoggerService
        AuditLoggerService.log_action(
            user=request.user,
            action='verify_user',
            model=User,
            object_id=user.id,
            changes={'is_verified': True}
        )
        
        serializer = self.get_serializer(user)
        return Response(serializer.data)

    @action(detail=True, methods=['post'], permission_classes=[IsAdminUser])
    def suspend(self, request, pk=None):
        """Admin action to suspend a user."""
        user = self.get_object()
        reason = request.data.get('reason', 'No reason provided')
        
        user.is_active = False
        user.save()
        
        # Log the action
        from services.audit_logger import AuditLoggerService
        AuditLoggerService.log_action(
            user=request.user,
            action='suspend_user',
            model=User,
            object_id=user.id,
            changes={'is_active': False, 'reason': reason}
        )
        
        serializer = self.get_serializer(user)
        return Response(serializer.data)


class UserPreferenceViewSet(viewsets.ModelViewSet):
    """Manage user preferences for personalized recommendations"""
    serializer_class = UserPreferenceSerializer
    permission_classes = [IsAuthenticated]
    
    def get_queryset(self):
        return UserPreference.objects.filter(user=self.request.user)
    
    def get_object(self):
        # Get or create preferences for the current user
        obj, created = UserPreference.objects.get_or_create(user=self.request.user)
        return obj
    
    @action(detail=False, methods=['get'])
    def my_preferences(self, request):
        """Get current user's preferences"""
        preferences, created = UserPreference.objects.get_or_create(user=request.user)
        serializer = self.get_serializer(preferences)
        return Response(serializer.data)
    
    @action(detail=False, methods=['post', 'put', 'patch'])
    def update_preferences(self, request):
        """Update current user's preferences"""
        preferences, created = UserPreference.objects.get_or_create(user=request.user)
        serializer = self.get_serializer(preferences, data=request.data, partial=True)
        if serializer.is_valid():
            serializer.save()
            return Response(serializer.data)
        return Response(serializer.errors, status=status.HTTP_400_BAD_REQUEST)
    
    @action(detail=False, methods=['post'])
    def update_location(self, request):
        """Update user's last known location"""
        lat = request.data.get('latitude')
        lng = request.data.get('longitude')
        
        if not lat or not lng:
            return Response(
                {'error': 'latitude and longitude are required'},
                status=status.HTTP_400_BAD_REQUEST
            )
        
        preferences, created = UserPreference.objects.get_or_create(user=request.user)
        preferences.last_latitude = float(lat)
        preferences.last_longitude = float(lng)
        preferences.save()
        
        return Response({'status': 'location updated'})

class UserPropertyInteractionViewSet(viewsets.ModelViewSet):
    """Track user interactions with properties"""
    serializer_class = UserPropertyInteractionSerializer
    permission_classes = [IsAuthenticated]
    http_method_names = ['get', 'post']  # Only allow read and create
    
    def get_queryset(self):
        return UserPropertyInteraction.objects.filter(user=self.request.user)
    
    def perform_create(self, serializer):
        serializer.save(user=self.request.user)
    
    @action(detail=False, methods=['post'])
    def track_view(self, request):
        """Track when user views a property"""
        property_id = request.data.get('property_id')
        duration = request.data.get('duration_seconds', 0)
        
        if not property_id:
            return Response(
                {'error': 'property_id is required'},
                status=status.HTTP_400_BAD_REQUEST
            )
        
        interaction = UserPropertyInteraction.objects.create(
            user=request.user,
            property_id=property_id,
            interaction_type='view',
            viewed_duration_seconds=duration
        )
        
        serializer = self.get_serializer(interaction)
        return Response(serializer.data, status=status.HTTP_201_CREATED)

