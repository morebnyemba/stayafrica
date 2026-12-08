"""
Two-factor sign-in for Google/Facebook/Apple accounts, the challenge-based
second step, and 2FA management for accounts without a password.
"""
from unittest import mock

import pyotp
import pytest
from django.core import signing
from rest_framework.test import APIClient

from apps.users.models import User
from apps.users.two_factor_challenge import CHALLENGE_SALT, issue_challenge

LOGIN_URL = '/api/v1/auth/login/'
LOGIN_2FA_URL = '/api/v1/auth/login/2fa/'
GOOGLE_LOGIN_URL = '/api/v1/auth/social/google/login/'
PASSWORD = 'Sunset-Harbour-42'

GOOGLE_PROFILE = {
    'id': 'g-123',
    'email': 'ama@example.com',
    'given_name': 'Ama',
    'family_name': 'Mensah',
    'verified_email': True,
}


def _enable_2fa(user):
    secret = pyotp.random_base32()
    user.two_factor_enabled = True
    user.two_factor_secret = secret
    user.backup_codes = ['aaaa1111-bbbb2222']
    user.save()
    return secret


@pytest.fixture
def social_user(db):
    # Created by Google sign-in: no usable password.
    return User.objects.create_user(
        username='ama@example.com', email='ama@example.com', google_id='g-123', is_verified=True,
    )


def _google_login(client):
    with mock.patch(
        'apps.users.views_social._exchange_google_code', return_value=(GOOGLE_PROFILE, None)
    ):
        return client.post(
            GOOGLE_LOGIN_URL, {'code': 'abc', 'redirect_uri': 'https://x/cb'}, format='json'
        )


@pytest.mark.django_db
def test_social_login_without_2fa_returns_tokens(social_user):
    res = _google_login(APIClient())
    assert res.status_code == 200, res.data
    assert res.data['access'] and res.data['refresh']


@pytest.mark.django_db
def test_social_login_with_2fa_requires_second_step(social_user):
    secret = _enable_2fa(social_user)
    client = APIClient()

    res = _google_login(client)
    assert res.status_code == 200, res.data
    assert res.data['two_factor_required'] is True
    assert 'access' not in res.data and 'refresh' not in res.data
    challenge = res.data['challenge']

    wrong = client.post(LOGIN_2FA_URL, {'challenge': challenge, 'token': '000000'}, format='json')
    assert wrong.status_code == 401

    ok = client.post(
        LOGIN_2FA_URL, {'challenge': challenge, 'token': pyotp.TOTP(secret).now()}, format='json'
    )
    assert ok.status_code == 200, ok.data
    assert ok.data['access']
    assert ok.data['user']['email'] == 'ama@example.com'


@pytest.mark.django_db
def test_social_login_2fa_with_backup_code(social_user):
    _enable_2fa(social_user)
    client = APIClient()
    challenge = _google_login(client).data['challenge']
    res = client.post(
        LOGIN_2FA_URL, {'challenge': challenge, 'backup_code': ' AAAA1111-BBBB2222 '}, format='json'
    )
    assert res.status_code == 200, res.data
    social_user.refresh_from_db()
    assert social_user.backup_codes == []


@pytest.mark.django_db
def test_challenge_without_code_does_not_issue_tokens(social_user):
    _enable_2fa(social_user)
    client = APIClient()
    challenge = _google_login(client).data['challenge']
    res = client.post(LOGIN_2FA_URL, {'challenge': challenge}, format='json')
    assert res.status_code == 401
    assert 'access' not in res.data


@pytest.mark.django_db
def test_tampered_or_expired_challenge_is_rejected(social_user):
    secret = _enable_2fa(social_user)
    client = APIClient()
    code = pyotp.TOTP(secret).now()

    tampered = issue_challenge(social_user)[:-2] + 'xx'
    assert client.post(LOGIN_2FA_URL, {'challenge': tampered, 'token': code}, format='json').status_code == 401

    forged = signing.dumps({'uid': social_user.pk, 'sf': 'x'}, salt='wrong-salt')
    assert client.post(LOGIN_2FA_URL, {'challenge': forged, 'token': code}, format='json').status_code == 401

    challenge = issue_challenge(social_user)
    with mock.patch('apps.users.two_factor_challenge.CHALLENGE_MAX_AGE', -1):
        res = client.post(LOGIN_2FA_URL, {'challenge': challenge, 'token': code}, format='json')
    assert res.status_code == 401
    assert res.data.get('challenge_expired') is True or 'expired' in str(res.data).lower()


@pytest.mark.django_db
def test_challenge_is_invalidated_when_2fa_is_reset(social_user):
    _enable_2fa(social_user)
    challenge = issue_challenge(social_user)
    new_secret = _enable_2fa(social_user)  # user set 2FA up again
    res = APIClient().post(
        LOGIN_2FA_URL, {'challenge': challenge, 'token': pyotp.TOTP(new_secret).now()}, format='json'
    )
    assert res.status_code == 401


@pytest.mark.django_db
def test_password_login_returns_challenge_usable_for_second_step(db):
    user = User.objects.create_user(username='kofi', email='kofi@example.com', password=PASSWORD)
    secret = _enable_2fa(user)
    client = APIClient()
    first = client.post(LOGIN_URL, {'email': 'kofi@example.com', 'password': PASSWORD}, format='json')
    assert first.status_code == 200
    assert first.data['two_factor_required'] is True
    res = client.post(
        LOGIN_2FA_URL,
        {'challenge': first.data['challenge'], 'token': pyotp.TOTP(secret).now()},
        format='json',
    )
    assert res.status_code == 200, res.data
    assert res.data['access']


@pytest.mark.django_db
def test_second_step_requires_challenge_or_credentials(db):
    res = APIClient().post(LOGIN_2FA_URL, {'token': '123456'}, format='json')
    assert res.status_code == 400


# ── 2FA management ─────────────────────────────────────────────────────────

@pytest.mark.django_db
def test_setup_2fa_returns_qr_code(social_user):
    client = APIClient()
    client.force_authenticate(social_user)
    res = client.post('/api/v1/2fa/setup/')
    assert res.status_code == 200, res.data
    assert res.data['qr_code'].startswith('data:image/png;base64,')
    assert len(res.data['backup_codes']) == 8


@pytest.mark.django_db
def test_status_reports_whether_account_has_password(social_user):
    client = APIClient()
    client.force_authenticate(social_user)
    assert client.get('/api/v1/2fa/status/').data == {
        'two_factor_enabled': False, 'has_password': False, 'backup_codes_remaining': 0,
    }


@pytest.mark.django_db
def test_social_only_user_disables_2fa_with_code(social_user):
    secret = _enable_2fa(social_user)
    client = APIClient()
    client.force_authenticate(social_user)

    assert client.post('/api/v1/2fa/disable/', {'token': '000000'}, format='json').status_code == 400
    res = client.post('/api/v1/2fa/disable/', {'token': pyotp.TOTP(secret).now()}, format='json')
    assert res.status_code == 200, res.data
    social_user.refresh_from_db()
    assert social_user.two_factor_enabled is False


@pytest.mark.django_db
def test_password_user_still_needs_password_to_disable(db):
    user = User.objects.create_user(username='kofi', email='kofi@example.com', password=PASSWORD)
    secret = _enable_2fa(user)
    client = APIClient()
    client.force_authenticate(user)
    # A code alone is not enough for an account that has a password.
    res = client.post('/api/v1/2fa/disable/', {'token': pyotp.TOTP(secret).now()}, format='json')
    assert res.status_code == 400
    res = client.post('/api/v1/2fa/backup-codes/regenerate/', {'password': PASSWORD}, format='json')
    assert res.status_code == 200, res.data
    assert client.post('/api/v1/2fa/disable/', {'password': PASSWORD}, format='json').status_code == 200
