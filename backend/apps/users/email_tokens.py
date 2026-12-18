"""
Stateless, single-use tokens for email verification and password reset.

Both flows use the same idea as Django's ``PasswordResetTokenGenerator``: the
token is an HMAC (keyed with SECRET_KEY) over a timestamp plus a fingerprint of
the user state the action changes. Once that state changes, every token issued
before it stops validating, so tokens are single-use without any server-side
storage. That removes the dependency on Redis (which runs with
``IGNORE_EXCEPTIONS`` and would silently drop tokens) and on all app instances
sharing one cache.

* Verification fingerprint: pk, email, is_verified. Verifying (or changing the
  email) invalidates every outstanding verification link.
* Reset fingerprint: pk, password hash, last_login, email. Resetting the
  password (or logging in) invalidates every outstanding reset link.

Nothing secret is embedded in the token: the HMAC is one-way and the payload
only carries the user's primary key and an issue timestamp.

The 6-digit verification *code* is the one stateful piece (a code is too short
to be an HMAC), kept in cache with an attempt counter. It is a convenience next
to the link: if the cache is down the link still works.
"""
from __future__ import annotations

import hashlib
import secrets
import time
from urllib.parse import urlparse

from django.conf import settings
from django.core.cache import cache
from django.utils.crypto import constant_time_compare, salted_hmac
from django.utils.encoding import force_bytes, force_str
from django.utils.http import base36_to_int, int_to_base36, urlsafe_base64_decode, urlsafe_base64_encode

EMAIL_VERIFICATION_TIMEOUT = int(getattr(settings, 'EMAIL_VERIFICATION_TIMEOUT', 60 * 60 * 24))
PASSWORD_RESET_LINK_TIMEOUT = int(getattr(settings, 'PASSWORD_RESET_LINK_TIMEOUT', 60 * 60))

VERIFICATION_CODE_LENGTH = 6
VERIFICATION_CODE_MAX_ATTEMPTS = 5
RESEND_COOLDOWN_SECONDS = 60


class _StateTokenGenerator:
    key_salt: str
    timeout: int

    def _fingerprint(self, user) -> str:
        raise NotImplementedError

    def _hash(self, user, timestamp: int) -> str:
        value = f'{user.pk}|{self._fingerprint(user)}|{timestamp}'
        return salted_hmac(self.key_salt, value, algorithm='sha256').hexdigest()[::2]

    def make_token(self, user) -> str:
        ts = int(time.time())
        return f'{int_to_base36(ts)}-{self._hash(user, ts)}'

    def check_token(self, user, token: str) -> bool:
        if not (user and token) or not isinstance(token, str):
            return False
        try:
            ts_b36, signature = token.split('-', 1)
            ts = base36_to_int(ts_b36)
        except ValueError:
            return False
        if not constant_time_compare(self._hash(user, ts), signature):
            return False
        age = int(time.time()) - ts
        return 0 <= age <= self.timeout


class EmailVerificationTokenGenerator(_StateTokenGenerator):
    key_salt = 'stayafrica.users.email_verification'
    timeout = EMAIL_VERIFICATION_TIMEOUT

    def _fingerprint(self, user) -> str:
        return f'{(user.email or "").lower()}|{int(bool(user.is_verified))}'


class PasswordResetTokenGenerator(_StateTokenGenerator):
    key_salt = 'stayafrica.users.password_reset'
    timeout = PASSWORD_RESET_LINK_TIMEOUT

    def _fingerprint(self, user) -> str:
        last_login = '' if user.last_login is None else user.last_login.replace(microsecond=0, tzinfo=None)
        return f'{user.password}|{last_login}|{(user.email or "").lower()}'


email_verification_tokens = EmailVerificationTokenGenerator()
password_reset_tokens = PasswordResetTokenGenerator()


# ── uid encoding ────────────────────────────────────────────────────────────

def encode_uid(user) -> str:
    return urlsafe_base64_encode(force_bytes(user.pk))


def decode_uid(uidb64: str):
    try:
        return force_str(urlsafe_base64_decode(uidb64))
    except (TypeError, ValueError, OverflowError, UnicodeDecodeError):
        return None


def make_password_reset_token(user) -> str:
    """Single opaque path segment: ``<uidb64>.<ts>-<hmac>``."""
    return f'{encode_uid(user)}.{password_reset_tokens.make_token(user)}'


def resolve_password_reset_token(token: str):
    """Return the user the token belongs to, or None if it is invalid/expired/used."""
    from apps.users.models import User

    if not token or '.' not in token:
        return None
    uidb64, raw = token.split('.', 1)
    pk = decode_uid(uidb64)
    if pk is None:
        return None
    try:
        user = User.objects.get(pk=pk, is_active=True)
    except (User.DoesNotExist, ValueError, TypeError):
        return None
    return user if password_reset_tokens.check_token(user, raw) else None


def resolve_email_verification_token(uidb64: str, token: str):
    from apps.users.models import User

    pk = decode_uid(uidb64 or '')
    if pk is None:
        return None
    try:
        user = User.objects.get(pk=pk)
    except (User.DoesNotExist, ValueError, TypeError):
        return None
    return user if email_verification_tokens.check_token(user, token) else None


# ── 6-digit verification code ───────────────────────────────────────────────

def _code_cache_key(user) -> str:
    return f'email_verify_code:{user.pk}'


def _hash_code(user, code: str) -> str:
    return salted_hmac('stayafrica.users.email_code', f'{user.pk}|{code}', algorithm='sha256').hexdigest()


def issue_verification_code(user) -> str:
    code = f'{secrets.randbelow(10 ** VERIFICATION_CODE_LENGTH):0{VERIFICATION_CODE_LENGTH}d}'
    cache.set(
        _code_cache_key(user),
        {'h': _hash_code(user, code), 'a': 0, 'e': (user.email or '').lower()},
        timeout=EMAIL_VERIFICATION_TIMEOUT,
    )
    return code


def check_verification_code(user, code: str) -> bool:
    """Constant-time check with a hard attempt cap; the code is burned on success or lockout."""
    code = ''.join(ch for ch in str(code or '') if ch.isdigit())
    if len(code) != VERIFICATION_CODE_LENGTH:
        return False
    key = _code_cache_key(user)
    stored = cache.get(key)
    if not stored or stored.get('e') != (user.email or '').lower():
        return False
    if constant_time_compare(stored.get('h', ''), _hash_code(user, code)):
        cache.delete(key)
        return True
    stored['a'] = stored.get('a', 0) + 1
    if stored['a'] >= VERIFICATION_CODE_MAX_ATTEMPTS:
        cache.delete(key)
    else:
        cache.set(key, stored, timeout=EMAIL_VERIFICATION_TIMEOUT)
    return False


def acquire_resend_slot(user) -> bool:
    """True if a verification email may be sent now (one per cooldown window)."""
    try:
        return bool(cache.add(f'email_verify_resend:{user.pk}', 1, timeout=RESEND_COOLDOWN_SECONDS))
    except Exception:
        return True


# ── Link origin allow-listing ───────────────────────────────────────────────

def _origin_of(url: str):
    parsed = urlparse(url or '')
    if parsed.scheme in ('http', 'https') and parsed.netloc:
        return f'{parsed.scheme}://{parsed.netloc}'.lower()
    return None


def trusted_frontend_url(request=None) -> str:
    """
    Base URL for links in auth emails.

    The request's Origin/Referer is honoured only when it is in the allow-list
    (FRONTEND_URL, CORS_ALLOWED_ORIGINS, EMAIL_LINK_ALLOWED_ORIGINS). Anything
    else falls back to FRONTEND_URL; otherwise an attacker could request a
    reset for a victim with ``Origin: https://evil.tld`` and receive the
    victim's valid token on their own host.
    """
    default = (getattr(settings, 'FRONTEND_URL', '') or '').rstrip('/')
    if request is None:
        return default
    allowed = {
        o for o in (
            _origin_of(default),
            *(_origin_of(u) for u in getattr(settings, 'CORS_ALLOWED_ORIGINS', [])),
            *(_origin_of(u) for u in getattr(settings, 'EMAIL_LINK_ALLOWED_ORIGINS', [])),
        ) if o
    }
    for candidate in (request.headers.get('Origin'), request.headers.get('Referer')):
        origin = _origin_of(candidate)
        if origin and origin in allowed:
            return origin
    return default


def legacy_user_hash(user) -> str:
    """Hash format used by verification links issued before the stateless tokens."""
    return hashlib.sha256(f'{user.id}{user.email}'.encode()).hexdigest()[:16]
