from django.urls import path, include
from rest_framework.routers import DefaultRouter
from rest_framework.permissions import AllowAny
from rest_framework_simplejwt.views import TokenRefreshView
from apps.users.views import (
    UserViewSet,
    CustomTokenObtainPairView,
    UserPreferenceViewSet,
    UserPropertyInteractionViewSet,
)
from apps.users import views_2fa, views_social
from apps.users.authentication import VersionedTokenRefreshSerializer
from apps.users.verification_views import (
    IdentityVerificationViewSet,
    VerificationSettingsViewSet
)

app_name = 'users'

router = DefaultRouter()
router.register(r'users', UserViewSet, basename='user')
# Register verification under users/ prefix to match frontend expectations
# DRF correctly handles this as: /api/v1/users/verification/ vs /api/v1/users/{id}/
# The literal 'verification' path is matched before the numeric ID pattern
router.register(r'users/verification', IdentityVerificationViewSet, basename='verification')
router.register(r'users/verification-settings', VerificationSettingsViewSet, basename='verification-settings')
router.register(r'preferences', UserPreferenceViewSet, basename='user-preference')
router.register(r'interactions', UserPropertyInteractionViewSet, basename='user-interaction')

urlpatterns = [
    path('', include(router.urls)),
    # Authentication endpoints
    path('auth/login/', CustomTokenObtainPairView.as_view(), name='token_obtain_pair'),
    path('auth/login/2fa/', views_2fa.login_with_2fa, name='login_with_2fa'),

    # Two-Factor Authentication
    path('2fa/setup/', views_2fa.setup_2fa, name='2fa_setup'),
    path('2fa/enable/', views_2fa.enable_2fa, name='2fa_enable'),
    path('2fa/disable/', views_2fa.disable_2fa, name='2fa_disable'),
    path('2fa/status/', views_2fa.get_2fa_status, name='2fa_status'),
    path('2fa/verify/', views_2fa.verify_token, name='2fa_verify'),
    path('2fa/backup-codes/regenerate/', views_2fa.regenerate_backup_codes, name='2fa_backup_codes_regenerate'),

    # Social Authentication (DB-stored credentials)
    path('auth/social/config/', views_social.social_auth_config, name='social_auth_config'),
    path('auth/social/<str:provider>/login/', views_social.social_login, name='social_login'),
    path(
        'auth/refresh/',
        TokenRefreshView.as_view(serializer_class=VersionedTokenRefreshSerializer),
        name='token_refresh',
    ),
    path(
        'auth/password-reset/',
        UserViewSet.as_view(
            {'post': 'request_password_reset'},
            permission_classes=[AllowAny],
        ),
        name='auth_password_reset'
    ),
    path(
        'auth/password-reset/confirm/',
        UserViewSet.as_view(
            {'post': 'confirm_password_reset'},
            permission_classes=[AllowAny],
        ),
        name='auth_password_reset_confirm'
    ),
    path(
        'auth/verify-email/',
        UserViewSet.as_view(
            {'post': 'verify_email'},
            permission_classes=[AllowAny],
        ),
        name='auth_verify_email'
    ),
]
