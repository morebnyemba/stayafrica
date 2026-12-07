/**
 * Phone number helpers (libphonenumber-js). Shared verbatim between web
 * (web/src/lib/phone.ts) and mobile (mobile/src/utils/phone.ts).
 *
 * Numbers are always sent to the API in E.164 (e.g. "+447911123456"). Users
 * pick their country code from a list and type the rest in any format —
 * spaces, dashes, a leading 0 trunk prefix, or even the full "+44…" number.
 */
import {
  AsYouType,
  parsePhoneNumberFromString,
  type CountryCode,
} from 'libphonenumber-js';

export interface PhoneValue {
  /** ISO country chosen in the dial-code picker */
  country: CountryCode;
  /** What the user typed after the dial code (display only) */
  national: string;
}

export type PhoneCheck =
  | { valid: true; e164: string; country?: CountryCode }
  | { valid: false; error: string };

/** Validate and normalise the picker + typed number to E.164. */
export function checkPhone({ country, national }: PhoneValue): PhoneCheck {
  const raw = national.trim();
  if (!raw) return { valid: false, error: 'Phone number is required' };

  // Allow pasting a full international number (+44… or 0044…) into the box.
  const input = raw.startsWith('00') ? `+${raw.slice(2)}` : raw;
  const parsed = parsePhoneNumberFromString(input, input.startsWith('+') ? undefined : country);

  if (!parsed || !parsed.isValid()) {
    return {
      valid: false,
      error: 'Enter a valid phone number for the selected country',
    };
  }
  return { valid: true, e164: parsed.number, country: parsed.country };
}

/** Format the national part as the user types ("7911123456" -> "7911 123456"). */
export function formatAsYouType(national: string, country: CountryCode): string {
  // Don't fight the user while they delete a trailing separator.
  if (/[\s-]$/.test(national)) return national;
  return new AsYouType(country).input(national);
}

/** Split a stored E.164 number back into picker + national parts. */
export function splitE164(value: string | null | undefined, fallback: CountryCode): PhoneValue {
  if (!value) return { country: fallback, national: '' };
  const parsed = parsePhoneNumberFromString(value.startsWith('+') ? value : `+${value}`);
  if (parsed?.country) {
    return { country: parsed.country, national: parsed.formatNational() };
  }
  return { country: fallback, national: value };
}

/** Human-friendly international display, e.g. "+44 7911 123456". */
export function formatPhoneForDisplay(value: string | null | undefined): string {
  if (!value) return '';
  const parsed = parsePhoneNumberFromString(value.startsWith('+') ? value : `+${value}`);
  return parsed ? parsed.formatInternational() : value;
}
