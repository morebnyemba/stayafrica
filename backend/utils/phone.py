"""
Phone number helpers built on Google's libphonenumber (``phonenumbers``).

All phone numbers are stored in E.164 format (e.g. ``+447911123456``) so they
are unambiguous across countries and usable by SMS / mobile-money providers.
Input is accepted in any common human format: spaces, dashes, dots,
parentheses, a ``00`` international prefix, or a national number together
with a region hint (``phone_country='GB'`` + ``07911 123456``).
"""
from __future__ import annotations

import re

import phonenumbers
from django.core.exceptions import ValidationError

INVALID_MESSAGE = (
    'Enter a valid phone number for the selected country, '
    'including the country code (e.g. +44 7911 123456).'
)


def _clean_region(region: str | None) -> str | None:
    if not region:
        return None
    region = str(region).strip().upper()
    if len(region) == 2 and region.isalpha():
        return region
    return None


def normalize_phone_number(raw: str | None, region: str | None = None) -> str:
    """
    Parse ``raw`` and return it in E.164 format.

    ``region`` is an optional ISO-3166 alpha-2 code used when the number is
    entered without a country code. Raises ``ValidationError`` when the number
    is not a valid, dialable number. Empty input returns ``''``.
    """
    if raw is None:
        return ''
    value = str(raw).strip()
    if not value:
        return ''

    # "00" is the international call prefix in most of the world (incl. UK
    # and most of Africa); libphonenumber only understands it with a region.
    if value.startswith('00'):
        value = '+' + value[2:]

    region = _clean_region(region)
    if not value.startswith('+') and region is None:
        # Digits only with no country: treat as international without "+".
        digits = re.sub(r'\D', '', value)
        value = f'+{digits}'

    try:
        parsed = phonenumbers.parse(value, region)
    except phonenumbers.NumberParseException as exc:
        raise ValidationError(INVALID_MESSAGE, code='invalid_phone') from exc

    if not phonenumbers.is_valid_number(parsed):
        raise ValidationError(INVALID_MESSAGE, code='invalid_phone')

    return phonenumbers.format_number(parsed, phonenumbers.PhoneNumberFormat.E164)


def validate_phone_number(value: str | None) -> None:
    """Model-level validator: accepts blank or a valid E.164 number."""
    if value:
        normalize_phone_number(value)
