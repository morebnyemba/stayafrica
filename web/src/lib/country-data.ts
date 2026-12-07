/**
 * Full list of countries / territories that have an international dialling
 * code (generated from `countries-list`, filtered to regions supported by
 * libphonenumber). This file is shared verbatim between web
 * (web/src/lib/country-data.ts) and mobile (mobile/src/utils/country-data.ts):
 * keep the two copies identical.
 */
import { getCountryCallingCode, type CountryCode } from 'libphonenumber-js';

export type { CountryCode };

export interface CountryOption {
  /** ISO 3166-1 alpha-2 code, e.g. "GB" */
  code: CountryCode;
  /** English display name, e.g. "United Kingdom" */
  name: string;
  /** International dialling code without "+", e.g. "44" */
  dialCode: string;
  /** Emoji flag, e.g. "🇬🇧" */
  flag: string;
}

const RAW: ReadonlyArray<readonly [string, string]> = [
  ["AF", "Afghanistan"],
  ["AX", "Åland Islands"],
  ["AL", "Albania"],
  ["DZ", "Algeria"],
  ["AS", "American Samoa"],
  ["AD", "Andorra"],
  ["AO", "Angola"],
  ["AI", "Anguilla"],
  ["AG", "Antigua and Barbuda"],
  ["AR", "Argentina"],
  ["AM", "Armenia"],
  ["AW", "Aruba"],
  ["AU", "Australia"],
  ["AT", "Austria"],
  ["AZ", "Azerbaijan"],
  ["BS", "Bahamas"],
  ["BH", "Bahrain"],
  ["BD", "Bangladesh"],
  ["BB", "Barbados"],
  ["BY", "Belarus"],
  ["BE", "Belgium"],
  ["BZ", "Belize"],
  ["BJ", "Benin"],
  ["BM", "Bermuda"],
  ["BT", "Bhutan"],
  ["BO", "Bolivia"],
  ["BQ", "Bonaire"],
  ["BA", "Bosnia and Herzegovina"],
  ["BW", "Botswana"],
  ["BR", "Brazil"],
  ["IO", "British Indian Ocean Territory"],
  ["VG", "British Virgin Islands"],
  ["BN", "Brunei"],
  ["BG", "Bulgaria"],
  ["BF", "Burkina Faso"],
  ["BI", "Burundi"],
  ["KH", "Cambodia"],
  ["CM", "Cameroon"],
  ["CA", "Canada"],
  ["CV", "Cape Verde"],
  ["KY", "Cayman Islands"],
  ["CF", "Central African Republic"],
  ["TD", "Chad"],
  ["CL", "Chile"],
  ["CN", "China"],
  ["CX", "Christmas Island"],
  ["CC", "Cocos (Keeling) Islands"],
  ["CO", "Colombia"],
  ["KM", "Comoros"],
  ["CK", "Cook Islands"],
  ["CR", "Costa Rica"],
  ["CI", "Côte d’Ivoire"],
  ["HR", "Croatia"],
  ["CU", "Cuba"],
  ["CW", "Curacao"],
  ["CY", "Cyprus"],
  ["CZ", "Czech Republic"],
  ["DK", "Denmark"],
  ["DJ", "Djibouti"],
  ["DM", "Dominica"],
  ["DO", "Dominican Republic"],
  ["CD", "DR Congo"],
  ["TL", "East Timor"],
  ["EC", "Ecuador"],
  ["EG", "Egypt"],
  ["SV", "El Salvador"],
  ["GQ", "Equatorial Guinea"],
  ["ER", "Eritrea"],
  ["EE", "Estonia"],
  ["SZ", "Eswatini"],
  ["ET", "Ethiopia"],
  ["FK", "Falkland Islands"],
  ["FO", "Faroe Islands"],
  ["FJ", "Fiji"],
  ["FI", "Finland"],
  ["FR", "France"],
  ["GF", "French Guiana"],
  ["PF", "French Polynesia"],
  ["GA", "Gabon"],
  ["GM", "Gambia"],
  ["GE", "Georgia"],
  ["DE", "Germany"],
  ["GH", "Ghana"],
  ["GI", "Gibraltar"],
  ["GR", "Greece"],
  ["GL", "Greenland"],
  ["GD", "Grenada"],
  ["GP", "Guadeloupe"],
  ["GU", "Guam"],
  ["GT", "Guatemala"],
  ["GG", "Guernsey"],
  ["GN", "Guinea"],
  ["GW", "Guinea-Bissau"],
  ["GY", "Guyana"],
  ["HT", "Haiti"],
  ["HN", "Honduras"],
  ["HK", "Hong Kong"],
  ["HU", "Hungary"],
  ["IS", "Iceland"],
  ["IN", "India"],
  ["ID", "Indonesia"],
  ["IR", "Iran"],
  ["IQ", "Iraq"],
  ["IE", "Ireland"],
  ["IM", "Isle of Man"],
  ["IL", "Israel"],
  ["IT", "Italy"],
  ["JM", "Jamaica"],
  ["JP", "Japan"],
  ["JE", "Jersey"],
  ["JO", "Jordan"],
  ["KZ", "Kazakhstan"],
  ["KE", "Kenya"],
  ["KI", "Kiribati"],
  ["XK", "Kosovo"],
  ["KW", "Kuwait"],
  ["KG", "Kyrgyzstan"],
  ["LA", "Laos"],
  ["LV", "Latvia"],
  ["LB", "Lebanon"],
  ["LS", "Lesotho"],
  ["LR", "Liberia"],
  ["LY", "Libya"],
  ["LI", "Liechtenstein"],
  ["LT", "Lithuania"],
  ["LU", "Luxembourg"],
  ["MO", "Macao"],
  ["MG", "Madagascar"],
  ["MW", "Malawi"],
  ["MY", "Malaysia"],
  ["MV", "Maldives"],
  ["ML", "Mali"],
  ["MT", "Malta"],
  ["MH", "Marshall Islands"],
  ["MQ", "Martinique"],
  ["MR", "Mauritania"],
  ["MU", "Mauritius"],
  ["YT", "Mayotte"],
  ["MX", "Mexico"],
  ["FM", "Micronesia"],
  ["MD", "Moldova"],
  ["MC", "Monaco"],
  ["MN", "Mongolia"],
  ["ME", "Montenegro"],
  ["MS", "Montserrat"],
  ["MA", "Morocco"],
  ["MZ", "Mozambique"],
  ["MM", "Myanmar (Burma)"],
  ["NA", "Namibia"],
  ["NR", "Nauru"],
  ["NP", "Nepal"],
  ["NL", "Netherlands"],
  ["NC", "New Caledonia"],
  ["NZ", "New Zealand"],
  ["NI", "Nicaragua"],
  ["NE", "Niger"],
  ["NG", "Nigeria"],
  ["NU", "Niue"],
  ["NF", "Norfolk Island"],
  ["KP", "North Korea"],
  ["MK", "North Macedonia"],
  ["MP", "Northern Mariana Islands"],
  ["NO", "Norway"],
  ["OM", "Oman"],
  ["PK", "Pakistan"],
  ["PW", "Palau"],
  ["PS", "Palestine"],
  ["PA", "Panama"],
  ["PG", "Papua New Guinea"],
  ["PY", "Paraguay"],
  ["PE", "Peru"],
  ["PH", "Philippines"],
  ["PL", "Poland"],
  ["PT", "Portugal"],
  ["PR", "Puerto Rico"],
  ["QA", "Qatar"],
  ["CG", "Republic of the Congo"],
  ["RE", "Reunion"],
  ["RO", "Romania"],
  ["RU", "Russia"],
  ["RW", "Rwanda"],
  ["BL", "Saint Barthelemy"],
  ["SH", "Saint Helena"],
  ["KN", "Saint Kitts and Nevis"],
  ["LC", "Saint Lucia"],
  ["MF", "Saint Martin"],
  ["PM", "Saint Pierre and Miquelon"],
  ["VC", "Saint Vincent and the Grenadines"],
  ["WS", "Samoa"],
  ["SM", "San Marino"],
  ["ST", "Sao Tome and Principe"],
  ["SA", "Saudi Arabia"],
  ["SN", "Senegal"],
  ["RS", "Serbia"],
  ["SC", "Seychelles"],
  ["SL", "Sierra Leone"],
  ["SG", "Singapore"],
  ["SX", "Sint Maarten"],
  ["SK", "Slovakia"],
  ["SI", "Slovenia"],
  ["SB", "Solomon Islands"],
  ["SO", "Somalia"],
  ["ZA", "South Africa"],
  ["KR", "South Korea"],
  ["SS", "South Sudan"],
  ["ES", "Spain"],
  ["LK", "Sri Lanka"],
  ["SD", "Sudan"],
  ["SR", "Suriname"],
  ["SJ", "Svalbard and Jan Mayen"],
  ["SE", "Sweden"],
  ["CH", "Switzerland"],
  ["SY", "Syria"],
  ["TW", "Taiwan"],
  ["TJ", "Tajikistan"],
  ["TZ", "Tanzania"],
  ["TH", "Thailand"],
  ["TG", "Togo"],
  ["TK", "Tokelau"],
  ["TO", "Tonga"],
  ["TT", "Trinidad and Tobago"],
  ["TN", "Tunisia"],
  ["TR", "Turkey"],
  ["TM", "Turkmenistan"],
  ["TC", "Turks and Caicos Islands"],
  ["TV", "Tuvalu"],
  ["VI", "U.S. Virgin Islands"],
  ["UG", "Uganda"],
  ["UA", "Ukraine"],
  ["AE", "United Arab Emirates"],
  ["GB", "United Kingdom"],
  ["US", "United States"],
  ["UY", "Uruguay"],
  ["UZ", "Uzbekistan"],
  ["VU", "Vanuatu"],
  ["VA", "Vatican City"],
  ["VE", "Venezuela"],
  ["VN", "Vietnam"],
  ["WF", "Wallis and Futuna"],
  ["EH", "Western Sahara"],
  ["YE", "Yemen"],
  ["ZM", "Zambia"],
  ["ZW", "Zimbabwe"],
];

export function flagEmoji(code: string): string {
  if (!/^[A-Za-z]{2}$/.test(code)) return '🏳️';
  return String.fromCodePoint(
    ...code.toUpperCase().split('').map((c) => 0x1f1e6 + c.charCodeAt(0) - 65),
  );
}

export const ALL_COUNTRIES: CountryOption[] = RAW.map(([code, name]) => ({
  code: code as CountryCode,
  name,
  dialCode: String(getCountryCallingCode(code as CountryCode)),
  flag: flagEmoji(code),
}));

/** Countries where hosts can currently list properties. */
export const HOST_MARKET_CODES: CountryCode[] = ['ZW', 'ZA', 'BW', 'NA', 'ZM'];

/** Shown at the top of country pickers (core markets + largest source markets). */
export const POPULAR_COUNTRY_CODES: CountryCode[] = [
  'ZW', 'ZA', 'BW', 'NA', 'ZM', 'GB', 'US', 'KE', 'NG',
];

const BY_CODE = new Map<string, CountryOption>(ALL_COUNTRIES.map((c) => [c.code, c]));
const BY_NAME = new Map<string, CountryOption>(ALL_COUNTRIES.map((c) => [c.name.toLowerCase(), c]));

const NAME_ALIASES: Record<string, string> = {
  uk: 'GB', 'great britain': 'GB', britain: 'GB', england: 'GB', scotland: 'GB', wales: 'GB',
  'northern ireland': 'GB', usa: 'US', 'united states of america': 'US', america: 'US',
  czechia: 'CZ', 'democratic republic of the congo': 'CD', congo: 'CG', swaziland: 'SZ',
  'ivory coast': 'CI', "cote d'ivoire": 'CI', korea: 'KR', 'russian federation': 'RU',
};

export function findCountryByCode(code?: string | null): CountryOption | undefined {
  if (!code) return undefined;
  return BY_CODE.get(code.toUpperCase());
}

/** Resolve a stored country name (or alias / ISO code) to a CountryOption. */
export function findCountryByName(name?: string | null): CountryOption | undefined {
  if (!name) return undefined;
  const key = name.trim().toLowerCase();
  return (
    BY_NAME.get(key) ??
    findCountryByCode(NAME_ALIASES[key]) ??
    (key.length === 2 ? findCountryByCode(key) : undefined)
  );
}

/**
 * Countries for a picker: popular ones first, then the rest alphabetically.
 * Pass `restrictTo` to limit the list (e.g. host markets).
 */
export function countriesForPicker(restrictTo?: readonly string[]): {
  popular: CountryOption[];
  rest: CountryOption[];
} {
  if (restrictTo) {
    return { popular: [], rest: ALL_COUNTRIES.filter((c) => restrictTo.includes(c.code)) };
  }
  const popularSet = new Set<string>(POPULAR_COUNTRY_CODES);
  return {
    popular: POPULAR_COUNTRY_CODES.map((c) => BY_CODE.get(c)).filter((c): c is CountryOption => !!c),
    rest: ALL_COUNTRIES.filter((c) => !popularSet.has(c.code)),
  };
}

const TIMEZONE_COUNTRY: Record<string, CountryCode> = {
  'Africa/Harare': 'ZW', 'Africa/Johannesburg': 'ZA', 'Africa/Gaborone': 'BW',
  'Africa/Windhoek': 'NA', 'Africa/Lusaka': 'ZM', 'Africa/Nairobi': 'KE', 'Africa/Lagos': 'NG',
  'Africa/Blantyre': 'MW', 'Africa/Maputo': 'MZ', 'Africa/Dar_es_Salaam': 'TZ',
  'Africa/Kampala': 'UG', 'Africa/Accra': 'GH', 'Africa/Cairo': 'EG',
  'Africa/Casablanca': 'MA', 'Africa/Addis_Ababa': 'ET', 'Europe/London': 'GB',
  'Europe/Dublin': 'IE', 'Australia/Sydney': 'AU', 'Australia/Melbourne': 'AU',
};

/**
 * Best-effort guess of the user's country from the device / browser time zone
 * and locale. Never asks for location permission.
 */
export function guessCountryCode(fallback: CountryCode = 'ZW'): CountryCode {
  try {
    const options = Intl.DateTimeFormat().resolvedOptions();
    const fromTz = TIMEZONE_COUNTRY[options.timeZone || ''];
    if (fromTz) return fromTz;
    const region = (options.locale || '').split('-').find((p) => /^[A-Z]{2}$/.test(p));
    if (region && BY_CODE.has(region)) return region as CountryCode;
  } catch {
    // Intl unavailable — fall through.
  }
  return fallback;
}
