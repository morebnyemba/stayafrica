"""
JWT session revocation via User.token_version.
"""
import pytest
from rest_framework.test import APIClient
from rest_framework_simplejwt.tokens import RefreshToken

from apps.users import email_tokens
from apps.users.authentication import revoke_all_sessions
from apps.users.models import User
from apps.users.serializers import issue_token_pair

PROFILE_URL = '/api/v1/users/profile/'
REFRESH_URL = '/api/v1/auth/refresh/'
OLD_PASSWORD = 'Old-Password-123'
NEW_PASSWORD = 'Kalahari-Sunrise-77'


@pytest.fixture(autouse=True)
def quiet_email(settings):
    settings.AUTH_EMAIL_DELIVERY = 'celery'  # on_commit never fires in tests: no sends
    settings.EMAIL_BACKEND = 'django.core.mail.backends.locmem.EmailBackend'
    settings.CACHES = {
        name: {'BACKEND': 'django.core.cache.backends.locmem.LocMemCache', 'LOCATION': f'rev-{name}'}
        for name in settings.CACHES
    }


@pytest.fixture
def member(db):
    return User.objects.create_user(
        username='member', email='member@example.com', password=OLD_PASSWORD, is_verified=True,
    )


def _client(access):
    c = APIClient()
    c.credentials(HTTP_AUTHORIZATION=f'Bearer {access}')
    return c


def _refresh(refresh):
    return APIClient().post(REFRESH_URL, {'refresh': refresh}, format='json')


@pytest.mark.django_db
def test_tokens_work_until_revoked(member):
    pair = issue_token_pair(member)
    assert _client(pair['access']).get(PROFILE_URL).status_code == 200
    assert _refresh(pair['refresh']).status_code == 200

    revoke_all_sessions(member)

    assert _client(pair['access']).get(PROFILE_URL).status_code == 401
    assert _refresh(pair['refresh']).status_code == 401
    # Tokens issued after the revocation work.
    fresh = issue_token_pair(member)
    assert _client(fresh['access']).get(PROFILE_URL).status_code == 200


@pytest.mark.django_db
def test_rotated_refresh_keeps_version(member):
    pair = issue_token_pair(member)
    res = _refresh(pair['refresh'])
    assert res.status_code == 200
    assert _client(res.data['access']).get(PROFILE_URL).status_code == 200
    revoke_all_sessions(member)
    assert _client(res.data['access']).get(PROFILE_URL).status_code == 401
    if 'refresh' in res.data:
        assert _refresh(res.data['refresh']).status_code == 401


@pytest.mark.django_db
def test_legacy_tokens_without_claim_still_valid(member):
    """Deploying this must not log everyone out."""
    legacy = RefreshToken.for_user(member)
    assert 'tv' not in legacy.payload
    assert _client(str(legacy.access_token)).get(PROFILE_URL).status_code == 200
    assert _refresh(str(legacy)).status_code == 200
    revoke_all_sessions(member)
    assert _client(str(legacy.access_token)).get(PROFILE_URL).status_code == 401


@pytest.mark.django_db
def test_password_reset_revokes_sessions(member):
    pair = issue_token_pair(member)
    token = email_tokens.make_password_reset_token(member)
    res = APIClient().post('/api/v1/auth/password-reset/confirm/', {
        'token': token, 'new_password': NEW_PASSWORD,
    }, format='json')
    assert res.status_code == 200, res.data
    assert _client(pair['access']).get(PROFILE_URL).status_code == 401
    assert _refresh(pair['refresh']).status_code == 401


@pytest.mark.django_db
def test_change_password_signs_out_others_keeps_this_device(member):
    other_device = issue_token_pair(member)
    this_device = issue_token_pair(member)
    res = _client(this_device['access']).post('/api/v1/users/change_password/', {
        'old_password': OLD_PASSWORD, 'new_password': NEW_PASSWORD,
    }, format='json')
    assert res.status_code == 200, res.data
    assert _client(other_device['access']).get(PROFILE_URL).status_code == 401
    assert _client(this_device['access']).get(PROFILE_URL).status_code == 401
    assert _client(res.data['access']).get(PROFILE_URL).status_code == 200
    assert _refresh(res.data['refresh']).status_code == 200


@pytest.mark.django_db
def test_logout_all(member):
    pair = issue_token_pair(member)
    c = _client(pair['access'])
    assert c.post('/api/v1/users/logout_all/').status_code == 200
    assert c.get(PROFILE_URL).status_code == 401


@pytest.mark.django_db
def test_stale_instance_save_cannot_undo_revocation(member):
    stale = User.objects.get(pk=member.pk)
    revoke_all_sessions(member)
    stale.first_name = 'Changed'
    stale.save()
    member.refresh_from_db()
    assert member.token_version == 1
    assert member.first_name == 'Changed'


@pytest.mark.django_db
def test_inactive_user_cannot_refresh(member):
    pair = issue_token_pair(member)
    User.objects.filter(pk=member.pk).update(is_active=False)
    assert _refresh(pair['refresh']).status_code == 401


@pytest.mark.django_db
def test_websocket_auth_respects_revocation(member):
    from asgiref.sync import async_to_sync
    from apps.users.auth_middleware import get_user_from_token

    access = issue_token_pair(member)['access']
    assert async_to_sync(get_user_from_token)(access).pk == member.pk
    revoke_all_sessions(member)
    assert async_to_sync(get_user_from_token)(access).is_anonymous
