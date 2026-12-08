"""
Short-lived, signed "second step" tickets for two-factor sign-in.

When an account with 2FA signs in (password or Google/Facebook/Apple), it
gets a challenge instead of JWTs. The client sends the challenge back to
/auth/login/2fa/ with an authenticator or backup code. The client therefore
never has to keep the user's password, and social sign-ins, which have no
password, can finish 2FA too.

The challenge is bound to the user's current 2FA secret, so turning 2FA off
or setting it up again invalidates outstanding challenges.
"""
import hashlib

from django.contrib.auth import get_user_model
from django.core import signing

CHALLENGE_SALT = 'users.two-factor-login-challenge'
CHALLENGE_MAX_AGE = 5 * 60  # seconds

User = get_user_model()


def _secret_fingerprint(user) -> str:
    return hashlib.sha256((user.two_factor_secret or '').encode()).hexdigest()[:16]


def issue_challenge(user) -> str:
    return signing.dumps({'uid': user.pk, 'sf': _secret_fingerprint(user)}, salt=CHALLENGE_SALT)


def resolve_challenge(challenge: str):
    """Return the active 2FA user for a valid challenge, else None."""
    try:
        data = signing.loads(challenge, salt=CHALLENGE_SALT, max_age=CHALLENGE_MAX_AGE)
    except signing.BadSignature:  # includes SignatureExpired
        return None
    user = User.objects.filter(pk=data.get('uid'), is_active=True).first()
    if user is None or not user.two_factor_enabled:
        return None
    if data.get('sf') != _secret_fingerprint(user):
        return None
    return user


def two_factor_required_response(user) -> dict:
    return {
        'two_factor_required': True,
        'email': user.email,
        'challenge': issue_challenge(user),
        'challenge_expires_in': CHALLENGE_MAX_AGE,
    }
