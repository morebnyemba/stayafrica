"""
Email verification and password reset flows.
"""
import re

import pytest
from django.core import mail
from rest_framework.test import APIClient

from apps.users import email_tokens
from apps.users.models import User

RESET_URL = '/api/v1/auth/password-reset/'
RESET_CONFIRM_URL = '/api/v1/auth/password-reset/confirm/'
VERIFY_URL = '/api/v1/auth/verify-email/'
RESEND_URL = '/api/v1/users/resend_verification/'
REGISTER_URL = '/api/v1/users/register/'
NEW_PASSWORD = 'Kalahari-Sunrise-77'


@pytest.fixture(autouse=True)
def email_settings(settings):
    settings.AUTH_EMAIL_DELIVERY = 'sync'
    settings.EMAIL_BACKEND = 'django.core.mail.backends.locmem.EmailBackend'
    settings.FRONTEND_URL = 'https://stayafrica.app'
    settings.CORS_ALLOWED_ORIGINS = ['https://stayafrica.app', 'http://localhost:3000']
    settings.EMAIL_LINK_ALLOWED_ORIGINS = []
    settings.CACHES = {
        name: {'BACKEND': 'django.core.cache.backends.locmem.LocMemCache', 'LOCATION': f'test-{name}'}
        for name in settings.CACHES
    }
    from django.core.cache import caches
    for name in settings.CACHES:
        caches[name].clear()


@pytest.fixture
def member(db):
    return User.objects.create_user(
        username='member', email='member@example.com', password='Old-Password-123',
        first_name='Tendai', is_verified=False,
    )


def _post(client, url, data, capture, **headers):
    with capture(execute=True):
        return client.post(url, data, format='json', **headers)


def _reset_token_from_outbox():
    body = mail.outbox[-1].body
    match = re.search(r'/reset-password/(\S+)', body)
    assert match, body
    return match.group(1)


# ── Password reset ─────────────────────────────────────────────────────────

@pytest.mark.django_db
def test_password_reset_round_trip(member, django_capture_on_commit_callbacks):
    client = APIClient()
    res = _post(client, RESET_URL, {'email': 'MEMBER@example.com'}, django_capture_on_commit_callbacks)
    assert res.status_code == 200
    assert len(mail.outbox) == 1
    msg = mail.outbox[0]
    assert msg.to == ['member@example.com']
    assert msg.alternatives and 'text/html' == msg.alternatives[0][1]
    token = _reset_token_from_outbox()
    assert 'https://stayafrica.app/reset-password/' in msg.body

    res = _post(client, RESET_CONFIRM_URL, {
        'token': token, 'new_password': NEW_PASSWORD, 'confirm_password': NEW_PASSWORD,
    }, django_capture_on_commit_callbacks)
    assert res.status_code == 200, res.data
    member.refresh_from_db()
    assert member.check_password(NEW_PASSWORD)
    # Following an emailed link proves inbox ownership.
    assert member.is_verified is True
    # Security notice is sent.
    assert mail.outbox[-1].subject == 'Your StayAfrica password was changed'

    # Single use: the same link no longer works.
    res = _post(client, RESET_CONFIRM_URL, {
        'token': token, 'new_password': 'Another-Strong-Pass-9',
    }, django_capture_on_commit_callbacks)
    assert res.status_code == 400


@pytest.mark.django_db
def test_reset_token_does_not_leak_password_hash(member):
    token = email_tokens.make_password_reset_token(member)
    import base64
    for part in re.split(r'[.\-]', token):
        try:
            decoded = base64.urlsafe_b64decode(part + '=' * (-len(part) % 4))
        except Exception:
            continue
        assert member.password.encode() not in decoded
    assert member.password not in token


@pytest.mark.django_db
def test_reset_link_ignores_untrusted_origin(member, django_capture_on_commit_callbacks):
    client = APIClient()
    _post(client, RESET_URL, {'email': member.email}, django_capture_on_commit_callbacks,
          HTTP_ORIGIN='https://evil.example')
    assert 'evil.example' not in mail.outbox[-1].body
    assert 'https://stayafrica.app/reset-password/' in mail.outbox[-1].body


@pytest.mark.django_db
def test_reset_link_honours_allowlisted_origin(member, django_capture_on_commit_callbacks):
    client = APIClient()
    _post(client, RESET_URL, {'email': member.email}, django_capture_on_commit_callbacks,
          HTTP_ORIGIN='http://localhost:3000')
    assert 'http://localhost:3000/reset-password/' in mail.outbox[-1].body


@pytest.mark.django_db
def test_reset_unknown_email_is_indistinguishable(db, django_capture_on_commit_callbacks):
    res = _post(APIClient(), RESET_URL, {'email': 'nobody@example.com'}, django_capture_on_commit_callbacks)
    assert res.status_code == 200
    assert len(mail.outbox) == 0


@pytest.mark.django_db
def test_reset_rejects_tampered_and_garbage_tokens(member, django_capture_on_commit_callbacks):
    token = email_tokens.make_password_reset_token(member)
    for bad in (token[:-1] + ('0' if token[-1] != '0' else '1'), 'garbage', 'abc.def-ghi', ''):
        res = _post(APIClient(), RESET_CONFIRM_URL, {'token': bad, 'new_password': NEW_PASSWORD},
                    django_capture_on_commit_callbacks)
        assert res.status_code == 400


@pytest.mark.django_db
def test_reset_token_expires(member, monkeypatch):
    token = email_tokens.make_password_reset_token(member)
    import time as _time
    real = _time.time
    monkeypatch.setattr(email_tokens.time, 'time', lambda: real() + email_tokens.PASSWORD_RESET_LINK_TIMEOUT + 5)
    assert email_tokens.resolve_password_reset_token(token) is None


# ── Email verification ─────────────────────────────────────────────────────

def _verification_parts():
    body = mail.outbox[-1].body
    link = re.search(r'/verify/([^/\s]+)/(\S+)', body)
    code = re.search(r'verification code: (\d{6})', body)
    assert link and code, body
    return link.group(1), link.group(2), code.group(1)


@pytest.mark.django_db
def test_register_sends_link_and_code(db, django_capture_on_commit_callbacks):
    from apps.users.tests.test_auth_flows import _payload
    res = _post(APIClient(), REGISTER_URL, _payload(), django_capture_on_commit_callbacks)
    assert res.status_code == 201, res.data
    assert len(mail.outbox) == 1
    uid, token, code = _verification_parts()
    assert code in mail.outbox[0].subject


@pytest.mark.django_db
def test_verify_with_link(member, django_capture_on_commit_callbacks):
    client = APIClient()
    client.force_authenticate(member)
    _post(client, RESEND_URL, {}, django_capture_on_commit_callbacks)
    uid, token, _ = _verification_parts()

    res = _post(APIClient(), VERIFY_URL, {'user_hash': uid, 'token': token}, django_capture_on_commit_callbacks)
    assert res.status_code == 200, res.data
    assert 'access' in res.data and 'refresh' in res.data
    member.refresh_from_db()
    assert member.is_verified is True

    # Reusing the link is harmless.
    res = _post(APIClient(), VERIFY_URL, {'user_hash': uid, 'token': token}, django_capture_on_commit_callbacks)
    assert res.status_code == 200
    assert res.data['status'] == 'Account already verified'


@pytest.mark.django_db
def test_verify_with_code(member, django_capture_on_commit_callbacks):
    client = APIClient()
    client.force_authenticate(member)
    _post(client, RESEND_URL, {}, django_capture_on_commit_callbacks)
    _, _, code = _verification_parts()

    res = _post(APIClient(), VERIFY_URL, {'email': 'Member@Example.com', 'code': code},
                django_capture_on_commit_callbacks)
    assert res.status_code == 200, res.data
    member.refresh_from_db()
    assert member.is_verified is True


@pytest.mark.django_db
def test_code_locks_after_max_attempts(member):
    code = email_tokens.issue_verification_code(member)
    wrong = '000000' if code != '000000' else '111111'
    for _ in range(email_tokens.VERIFICATION_CODE_MAX_ATTEMPTS):
        assert email_tokens.check_verification_code(member, wrong) is False
    # The real code is burned too.
    assert email_tokens.check_verification_code(member, code) is False


@pytest.mark.django_db
def test_verify_account_with_code(member):
    code = email_tokens.issue_verification_code(member)
    client = APIClient()
    client.force_authenticate(member)
    assert client.post('/api/v1/users/verify_account/', {'code': '12'}, format='json').status_code == 400
    res = client.post('/api/v1/users/verify_account/', {'code': code}, format='json')
    assert res.status_code == 200
    member.refresh_from_db()
    assert member.is_verified is True


@pytest.mark.django_db
def test_verification_link_invalid_after_email_change(member):
    token = email_tokens.email_verification_tokens.make_token(member)
    uid = email_tokens.encode_uid(member)
    member.email = 'changed@example.com'
    member.save()
    assert email_tokens.resolve_email_verification_token(uid, token) is None


@pytest.mark.django_db
def test_resend_has_cooldown(member, django_capture_on_commit_callbacks):
    client = APIClient()
    client.force_authenticate(member)
    assert _post(client, RESEND_URL, {}, django_capture_on_commit_callbacks).status_code == 200
    assert _post(client, RESEND_URL, {}, django_capture_on_commit_callbacks).status_code == 429
    assert len(mail.outbox) == 1


@pytest.mark.django_db
def test_anonymous_resend_is_generic(member, django_capture_on_commit_callbacks):
    known = _post(APIClient(), RESEND_URL, {'email': member.email}, django_capture_on_commit_callbacks)
    unknown = _post(APIClient(), RESEND_URL, {'email': 'ghost@example.com'}, django_capture_on_commit_callbacks)
    assert known.status_code == unknown.status_code == 200
    assert known.data == unknown.data
    assert len(mail.outbox) == 1


@pytest.mark.django_db
def test_all_templates_render():
    from tasks.email_tasks import render_email
    names = [
        'verification_email', 'password_reset', 'password_changed', 'booking_confirmation',
        'host_new_booking', 'payment_receipt', 'identity_verification_approved',
        'identity_verification_rejected',
    ]
    for name in names:
        html, text, _ = render_email(name, {'user_name': 'A & B', 'rejection_reason': 'x'})
        assert '<html' in html and text
        assert '&amp;' not in text
