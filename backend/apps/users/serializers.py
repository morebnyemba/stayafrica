from rest_framework import serializers
from apps.users.models import User, UserPreference, UserPropertyInteraction
from django.contrib.auth.models import update_last_login
from django.core.exceptions import ValidationError as DjangoValidationError
from rest_framework import exceptions
from rest_framework_simplejwt.serializers import TokenObtainPairSerializer
from rest_framework_simplejwt.settings import api_settings as jwt_settings
from utils.phone import normalize_phone_number


SELF_SERVICE_ROLES = ('guest', 'host')


def _normalize_phone_or_raise(value, region=None):
    try:
        return normalize_phone_number(value, region)
    except DjangoValidationError as exc:
        raise serializers.ValidationError({'phone_number': exc.messages})

class UserSerializer(serializers.ModelSerializer):
    is_identity_verified = serializers.SerializerMethodField()
    password = serializers.CharField(
        write_only=True,
        min_length=8,
        error_messages={
            'min_length': 'Password must be at least 8 characters long.',
            'required': 'Password is required.',
            'blank': 'Password is required.',
        }
    )
    username = serializers.CharField(required=False)
    first_name = serializers.CharField(
        required=True,
        min_length=2,
        max_length=50,
        error_messages={
            'required': 'First name is required.',
            'blank': 'First name is required.',
            'min_length': 'First name must be at least 2 characters.',
            'max_length': 'First name must be 50 characters or less.',
        }
    )
    last_name = serializers.CharField(
        required=True,
        min_length=2,
        max_length=50,
        error_messages={
            'required': 'Last name is required.',
            'blank': 'Last name is required.',
            'min_length': 'Last name must be at least 2 characters.',
            'max_length': 'Last name must be 50 characters or less.',
        }
    )
    phone_number = serializers.CharField(
        required=True,
        max_length=32,
        error_messages={
            'required': 'Phone number is required.',
            'blank': 'Phone number is required.',
        }
    )
    # Optional ISO-3166 alpha-2 hint used when the number has no country code.
    phone_country = serializers.CharField(
        write_only=True, required=False, allow_blank=True, max_length=2
    )
    country_of_residence = serializers.CharField(
        required=True,
        max_length=100,
        error_messages={
            'required': 'Country of residence is required.',
            'blank': 'Please select your country.',
        }
    )
    
    class Meta:
        model = User
        fields = [
            'id', 'email', 'username', 'first_name', 'last_name', 'phone_number', 'phone_country',
            'role', 'active_profile', 'country_of_residence', 'is_verified', 'is_identity_verified', 'is_staff', 'profile_picture',
            'bio', 'password', 'is_online', 'last_seen', 'created_at', 'updated_at'
        ]
        read_only_fields = [
            'id', 'created_at', 'updated_at', 'is_verified', 'is_staff', 'is_online', 'last_seen',
            'active_profile',
        ]
        extra_kwargs = {
            'email': {
                'error_messages': {
                    'required': 'Email address is required.',
                    'blank': 'Email address is required.',
                    'invalid': 'Please enter a valid email address.',
                    'unique': 'An account with this email already exists.',
                }
            },
        }
    
    def __init__(self, *args, **kwargs):
        super().__init__(*args, **kwargs)
        if self.instance is not None:
            # Updating an existing user (admin dashboard): password optional.
            self.fields['password'].required = False

    def _is_staff_request(self):
        request = self.context.get('request')
        user = getattr(request, 'user', None)
        return bool(user and user.is_authenticated and user.is_staff)

    def validate_email(self, value):
        value = (value or '').strip().lower()
        qs = User.objects.filter(email__iexact=value)
        if self.instance is not None:
            qs = qs.exclude(pk=self.instance.pk)
        if qs.exists():
            raise serializers.ValidationError('An account with this email already exists.')
        return value

    def validate_first_name(self, value):
        return value.strip()

    def validate_last_name(self, value):
        return value.strip()

    def validate_role(self, value):
        # Self-service sign-up may only create guests or hosts. Staff (admin
        # dashboard) can assign any role.
        if value not in SELF_SERVICE_ROLES and not self._is_staff_request():
            raise serializers.ValidationError('Please choose either guest or host.')
        return value

    def validate(self, attrs):
        attrs = super().validate(attrs)
        region = (attrs.pop('phone_country', '') or '').strip() or None
        if 'phone_number' in attrs:
            attrs['phone_number'] = _normalize_phone_or_raise(attrs['phone_number'], region)
        return attrs

    def create(self, validated_data):
        password = validated_data.pop('password')
        # Generate username from email if not provided
        if not validated_data.get('username'):
            base_username = validated_data.get('email', '').split('@')[0][:140] or 'user'
            username = base_username
            counter = 1
            while User.objects.filter(username__iexact=username).exists():
                username = f"{base_username}{counter}"
                counter += 1
            validated_data['username'] = username

        # Hosts land in host mode right after sign-up.
        if validated_data.get('role') == 'host':
            validated_data['active_profile'] = 'host'

        return User.objects.create_user(password=password, **validated_data)

    def update(self, instance, validated_data):
        password = validated_data.pop('password', None)
        instance = super().update(instance, validated_data)
        if password:
            instance.set_password(password)
            instance.save(update_fields=['password'])
        return instance

    def get_is_identity_verified(self, obj):
        return obj.is_identity_verified

class UserProfileSerializer(serializers.ModelSerializer):
    is_identity_verified = serializers.SerializerMethodField()
    phone_number = serializers.CharField(required=False, allow_blank=True, allow_null=True, max_length=32)
    phone_country = serializers.CharField(write_only=True, required=False, allow_blank=True, max_length=2)
    two_factor_enabled = serializers.BooleanField(read_only=True)

    class Meta:
        model = User
        fields = [
            'id', 'email', 'username', 'first_name', 'last_name', 'phone_number', 'phone_country',
            'role', 'active_profile', 'country_of_residence', 'is_verified', 'is_identity_verified', 'is_staff', 'profile_picture', 'bio',
            'is_online', 'last_seen', 'two_factor_enabled', 'created_at'
        ]
        read_only_fields = [
            'id', 'email', 'username', 'role', 'active_profile', 'is_verified', 'is_staff',
            'is_online', 'last_seen', 'two_factor_enabled', 'created_at',
        ]

    def validate(self, attrs):
        attrs = super().validate(attrs)
        region = (attrs.pop('phone_country', '') or '').strip() or None
        if attrs.get('phone_number'):
            attrs['phone_number'] = _normalize_phone_or_raise(attrs['phone_number'], region)
        elif 'phone_number' in attrs:
            attrs['phone_number'] = None
        return attrs

    def get_is_identity_verified(self, obj):
        return obj.is_identity_verified

class CustomTokenObtainPairSerializer(TokenObtainPairSerializer):
    """
    Email (or username) + password login.

    * Email matching is case-insensitive (sign-up lower-cases emails).
    * A single generic error is returned for unknown email / wrong password so
      attackers cannot enumerate accounts.
    * Accounts with 2FA enabled never receive tokens here; the client is told
      to complete the login at ``auth/login/2fa/``.
    * The user profile is returned alongside the tokens so clients do not
      need a second round-trip.
    """
    username_field = 'email'
    default_error_messages = {
        'no_active_account': 'Incorrect email or password.',
    }

    def __init__(self, *args, **kwargs):
        super().__init__(*args, **kwargs)
        self.fields['email'] = serializers.CharField(required=False, allow_blank=True)
        self.fields['username'] = serializers.CharField(required=False, allow_blank=True)

    @staticmethod
    def find_user(identifier):
        identifier = (identifier or '').strip()
        if not identifier:
            return None
        user = User.objects.filter(email__iexact=identifier).first()
        if user is None:
            user = User.objects.filter(username__iexact=identifier).first()
        return user

    def validate(self, attrs):
        identifier = attrs.get('email') or attrs.get('username')
        password = attrs.get('password') or ''

        if not identifier:
            raise serializers.ValidationError({'email': ['Email address is required.']})

        user = self.find_user(identifier)
        if user is None:
            # Run the hasher anyway so response time does not reveal whether
            # the account exists.
            User().set_password(password)
            raise exceptions.AuthenticationFailed(
                self.error_messages['no_active_account'], 'invalid_credentials'
            )

        if not user.check_password(password):
            raise exceptions.AuthenticationFailed(
                self.error_messages['no_active_account'], 'invalid_credentials'
            )

        if not user.is_active:
            raise exceptions.AuthenticationFailed(
                'This account has been deactivated. Please contact support.', 'inactive_account'
            )

        self.user = user

        if user.two_factor_enabled:
            from apps.users.two_factor_challenge import two_factor_required_response
            return two_factor_required_response(user)

        refresh = self.get_token(user)
        if jwt_settings.UPDATE_LAST_LOGIN:
            update_last_login(None, user)

        return {
            'refresh': str(refresh),
            'access': str(refresh.access_token),
            'user': UserProfileSerializer(user).data,
        }

    @classmethod
    def get_token(cls, user):
        token = super().get_token(user)
        token['email'] = user.email
        token['role'] = user.role
        token['active_profile'] = user.active_profile
        token['is_verified'] = user.is_verified
        token['is_identity_verified'] = user.is_identity_verified
        token['is_staff'] = user.is_staff
        from apps.users.authentication import TOKEN_VERSION_CLAIM
        token[TOKEN_VERSION_CLAIM] = user.token_version or 0
        return token


def issue_token_pair(user):
    refresh = CustomTokenObtainPairSerializer.get_token(user)
    return {
        'refresh': str(refresh),
        'access': str(refresh.access_token),
    }


class UserPreferenceSerializer(serializers.ModelSerializer):
    class Meta:
        model = UserPreference
        fields = [
            'id', 'preferred_property_types', 'preferred_min_price', 'preferred_max_price',
            'preferred_countries', 'preferred_cities', 'usual_guest_count',
            'preferred_amenities', 'last_latitude', 'last_longitude',
            'created_at', 'updated_at'
        ]
        read_only_fields = ['id', 'created_at', 'updated_at']


class UserPropertyInteractionSerializer(serializers.ModelSerializer):
    class Meta:
        model = UserPropertyInteraction
        fields = [
            'id', 'property_id', 'interaction_type', 'search_query',
            'viewed_duration_seconds', 'created_at'
        ]
        read_only_fields = ['id', 'created_at']

