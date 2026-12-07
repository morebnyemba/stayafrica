"""
Regression tests for authentication and phone-number handling.
"""
import pytest
from django.core.exceptions import ValidationError
from rest_framework.test import APIClient

from apps.users.models import User
from utils.phone import normalize_phone_number

REGISTER_URL = '/api/v1/users/register/'
LOGIN_URL = '/api/v1/auth/login/'
LOGIN_2FA_URL = '/api/v1/auth/login/2fa/'
STRONG_PASSWORD = 'Sunset-Harbour-42'


# ── Phone normalisation ────────────────────────────────────────────────────

@pytest.mark.parametrize('raw,region,expected', [
    ('+44 7911 123456', None, '+447911123456'),      # UK mobile, spaced
    ('+44 (0) 7911-123456', None, '+447911123456'),  # UK with trunk prefix
    ('0044 7911 123456', None, '+447911123456'),     # 00 international prefix
    ('07911 123456', 'GB', '+447911123456'),         # national + region hint
    ('+44 20 7946 0958', None, '+442079460958'),     # UK landline
    ('+263 77 123 4567', None, '+263771234567'),     # Zimbabwe
    ('0771234567', 'ZW', '+263771234567'),
    ('+27 82 123 4567', None, '+27821234567'),       # South Africa
    ('+1 (415) 555-2671', None, '+14155552671'),     # US
    ('447911123456', None, '+447911123456'),         # digits only
])
def test_normalize_phone_number_accepts_common_formats(raw, region, expected):
    assert normalize_phone_number(raw, region) == expected


@pytest.mark.parametrize('raw,region', [
    ('12345', None),
    ('+44 1234', None),
    ('not a number', None),
    ('07911 123456', None),  # national format without a country is ambiguous
])
def test_normalize_phone_number_rejects_invalid(raw, region):
    with pytest.raises(ValidationError):
        normalize_phone_number(raw, region)


def test_normalize_phone_number_blank():
    assert normalize_phone_number('') == ''
    assert normalize_phone_number(None) == ''


# ── Registration ───────────────────────────────────────────────────────────

def _payload(**overrides):
    data = {
        'email': 'Jane.Doe@Example.com',
        'password': STRONG_PASSWORD,
        'first_name': 'Jane',
        'last_name': 'Doe',
        'phone_number': '+44 7911 123456',
        'country_of_residence': 'United Kingdom',
        'role': 'guest',
    }
    data.update(overrides)
    return data


@pytest.mark.django_db
def test_register_accepts_uk_number_and_stores_e164():
    res = APIClient().post(REGISTER_URL, _payload(), format='json')
    assert res.status_code == 201, res.data
    user = User.objects.get(email='jane.doe@example.com')
    assert user.phone_number == '+447911123456'
    assert res.data['access'] and res.data['refresh']
    assert res.data['user']['email'] == 'jane.doe@example.com'


@pytest.mark.django_db
def test_register_uses_phone_country_hint():
    res = APIClient().post(
        REGISTER_URL,
        _payload(phone_number='07911 123456', phone_country='GB'),
        format='json',
    )
    assert res.status_code == 201, res.data
    assert User.objects.get().phone_number == '+447911123456'


@pytest.mark.django_db
def test_register_rejects_invalid_phone_with_clear_message():
    res = APIClient().post(REGISTER_URL, _payload(phone_number='+44 12'), format='json')
    assert res.status_code == 400
    assert 'phone_number' in res.data


@pytest.mark.django_db
def test_register_cannot_self_assign_admin_role():
    res = APIClient().post(REGISTER_URL, _payload(role='admin'), format='json')
    assert res.status_code == 400
    assert 'role' in res.data
    assert not User.objects.filter(role='admin').exists()


@pytest.mark.django_db
def test_register_host_starts_in_host_mode():
    res = APIClient().post(REGISTER_URL, _payload(role='host'), format='json')
    assert res.status_code == 201, res.data
    user = User.objects.get()
    assert user.role == 'host'
    assert user.active_profile == 'host'


@pytest.mark.django_db
def test_register_duplicate_email_is_case_insensitive():
    client = APIClient()
    assert client.post(REGISTER_URL, _payload(), format='json').status_code == 201
    res = client.post(REGISTER_URL, _payload(email='JANE.DOE@example.COM'), format='json')
    assert res.status_code == 400
    assert 'email' in res.data


# ── Login ──────────────────────────────────────────────────────────────────

@pytest.fixture
def user(db):
    return User.objects.create_user(
        username='jane', email='jane@example.com', password=STRONG_PASSWORD,
        first_name='Jane', last_name='Doe',
    )


@pytest.mark.django_db
def test_login_is_case_insensitive_and_returns_user(user):
    res = APIClient().post(
        LOGIN_URL, {'email': 'JANE@Example.com', 'password': STRONG_PASSWORD}, format='json'
    )
    assert res.status_code == 200, res.data
    assert res.data['access'] and res.data['refresh']
    assert res.data['user']['email'] == 'jane@example.com'


@pytest.mark.django_db
def test_login_does_not_reveal_whether_email_exists(user):
    client = APIClient()
    unknown = client.post(LOGIN_URL, {'email': 'nobody@example.com', 'password': 'x'}, format='json')
    wrong = client.post(LOGIN_URL, {'email': 'jane@example.com', 'password': 'x'}, format='json')
    assert unknown.status_code == wrong.status_code == 401
    assert str(unknown.data) == str(wrong.data)


@pytest.mark.django_db
def test_login_requires_second_factor_when_2fa_enabled(user):
    import pyotp
    secret = pyotp.random_base32()
    user.two_factor_enabled = True
    user.two_factor_secret = secret
    user.save()

    client = APIClient()
    res = client.post(LOGIN_URL, {'email': 'jane@example.com', 'password': STRONG_PASSWORD}, format='json')
    assert res.status_code == 200
    assert res.data.get('two_factor_required') is True
    assert 'access' not in res.data

    res = client.post(
        LOGIN_2FA_URL,
        {'email': 'jane@example.com', 'password': STRONG_PASSWORD, 'token': pyotp.TOTP(secret).now()},
        format='json',
    )
    assert res.status_code == 200, res.data
    assert res.data['access']
    assert res.data['user']['email'] == 'jane@example.com'


# ── Account access control ────────────────────────────────────────────────

@pytest.mark.django_db
def test_regular_user_cannot_list_or_edit_other_users(user):
    other = User.objects.create_user(username='bob', email='bob@example.com', password=STRONG_PASSWORD)
    client = APIClient()
    client.force_authenticate(user)

    assert client.get('/api/v1/users/').status_code == 403
    assert client.get(f'/api/v1/users/{other.id}/').status_code == 404
    assert client.patch(f'/api/v1/users/{other.id}/', {'first_name': 'X'}, format='json').status_code == 404
    assert client.delete(f'/api/v1/users/{other.id}/').status_code == 403


@pytest.mark.django_db
def test_verify_account_requires_token(user):
    client = APIClient()
    client.force_authenticate(user)
    res = client.post('/api/v1/users/verify_account/', {}, format='json')
    assert res.status_code == 400
    user.refresh_from_db()
    assert user.is_verified is False


@pytest.mark.django_db
def test_profile_update_normalises_phone(user):
    client = APIClient()
    client.force_authenticate(user)
    res = client.patch(
        '/api/v1/users/profile/',
        {'phone_number': '020 7946 0958', 'phone_country': 'GB'},
        format='json',
    )
    assert res.status_code == 200, res.data
    user.refresh_from_db()
    assert user.phone_number == '+442079460958'
