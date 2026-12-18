"""
Session revocation for stateless JWTs.

Every token carries a ``tv`` (token version) claim copied from
``User.token_version``. A token is accepted only while the two match, so
bumping the counter revokes every access *and* refresh token the user holds,
on every device, immediately.

* Request auth: ``JWTAuthentication.get_user`` already loads the user row on
  every request, so the comparison costs no extra query.
* Refresh: the refresh endpoint is checked as well, otherwise a stolen refresh
  token could mint fresh access tokens after a password reset.
* Tokens issued before this existed have no ``tv`` claim and count as version
  0, which matches every user's starting version, so deploying this does not
  log anyone out.

Compared with simplejwt's ``token_blacklist`` app, this also revokes access
tokens (which live for ACCESS_TOKEN_LIFETIME, 24h by default) and needs no
table that grows with every login.
"""
from django.contrib.auth import get_user_model
from django.db.models import F
from rest_framework_simplejwt.authentication import JWTAuthentication
from rest_framework_simplejwt.exceptions import AuthenticationFailed, InvalidToken
from rest_framework_simplejwt.serializers import TokenRefreshSerializer
from rest_framework_simplejwt.settings import api_settings
from rest_framework_simplejwt.tokens import RefreshToken

TOKEN_VERSION_CLAIM = 'tv'
REVOKED_MESSAGE = 'This session has been signed out. Please sign in again.'


def token_version_matches(token, user) -> bool:
    try:
        claimed = int(token.get(TOKEN_VERSION_CLAIM, 0))
    except (TypeError, ValueError):
        return False
    return claimed == (user.token_version or 0)


def revoke_all_sessions(user) -> int:
    """Invalidate every JWT issued to ``user``. Returns the new version."""
    User = get_user_model()
    User.objects.filter(pk=user.pk).update(token_version=F('token_version') + 1)
    user.refresh_from_db(fields=['token_version'])
    return user.token_version


class VersionedJWTAuthentication(JWTAuthentication):
    def get_user(self, validated_token):
        user = super().get_user(validated_token)
        if not token_version_matches(validated_token, user):
            raise AuthenticationFailed(REVOKED_MESSAGE, code='token_revoked')
        return user


class VersionedTokenRefreshSerializer(TokenRefreshSerializer):
    def validate(self, attrs):
        refresh = RefreshToken(attrs['refresh'])  # raises TokenError -> 401 for bad/expired tokens
        User = get_user_model()
        user_id = refresh.get(api_settings.USER_ID_CLAIM)
        user = User.objects.filter(**{api_settings.USER_ID_FIELD: user_id}).only(
            'pk', 'is_active', 'token_version'
        ).first()
        if user is None or not user.is_active or not token_version_matches(refresh, user):
            raise InvalidToken(REVOKED_MESSAGE)
        return super().validate(attrs)
