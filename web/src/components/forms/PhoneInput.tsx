'use client';

import React, { useId, useMemo } from 'react';
import { cn } from '@/lib/utils';
import { countriesForPicker, findCountryByCode, type CountryOption } from '@/lib/country-data';
import { formatAsYouType, type PhoneValue } from '@/lib/phone';
import { parsePhoneNumberFromString } from 'libphonenumber-js';

interface PhoneInputProps {
  label?: string;
  value: PhoneValue;
  onChange: (value: PhoneValue) => void;
  onBlur?: () => void;
  error?: string;
  helpText?: string;
  required?: boolean;
  disabled?: boolean;
  id?: string;
  className?: string;
}

/**
 * Dial-code picker (every country) + number box. The user never has to type
 * "+44"; pasting a full international number also works and switches the
 * picker to the right country automatically.
 */
export function PhoneInput({
  label = 'Phone number',
  value,
  onChange,
  onBlur,
  error,
  helpText,
  required,
  disabled,
  id,
  className,
}: PhoneInputProps) {
  const autoId = useId();
  const inputId = id || autoId;
  const { popular, rest } = useMemo(() => countriesForPicker(), []);
  const current = findCountryByCode(value.country);

  const handleNumber = (e: React.ChangeEvent<HTMLInputElement>) => {
    const typed = e.target.value;
    // Pasted/typed a full international number: follow its country.
    if (typed.startsWith('+') || typed.startsWith('00')) {
      const parsed = parsePhoneNumberFromString(typed.startsWith('00') ? `+${typed.slice(2)}` : typed);
      if (parsed?.country && parsed.isPossible()) {
        onChange({ country: parsed.country, national: parsed.formatNational() });
        return;
      }
      onChange({ ...value, national: typed });
      return;
    }
    onChange({ ...value, national: formatAsYouType(typed, value.country) });
  };

  const renderOption = (c: CountryOption) => (
    <option key={c.code} value={c.code}>
      {c.flag} {c.name} (+{c.dialCode})
    </option>
  );

  const borderClass = error
    ? 'border-error-500 focus-within:ring-error-500'
    : 'border-neutral-300 focus-within:border-primary-500 focus-within:ring-primary-500';

  return (
    <div className={cn('w-full', className)}>
      {label && (
        <label htmlFor={inputId} className="mb-2 block text-sm font-medium text-neutral-700">
          {label}
          {required && <span className="ml-1 text-error-500">*</span>}
        </label>
      )}
      <div
        className={cn(
          'flex h-11 w-full overflow-hidden rounded-lg border-2 bg-white transition-colors focus-within:ring-2 focus-within:ring-offset-2',
          borderClass,
          disabled && 'bg-neutral-100',
        )}
      >
        {/* The select is visually compact (flag + code) but lists full names */}
        <div className="relative flex shrink-0 items-center border-r border-neutral-200 bg-neutral-50">
          <span aria-hidden className="pointer-events-none flex items-center gap-1 pl-3 pr-6 text-base text-neutral-800">
            <span>{current?.flag}</span>
            <span className="tabular-nums">+{current?.dialCode}</span>
          </span>
          <svg aria-hidden className="pointer-events-none absolute right-1.5 h-4 w-4 text-neutral-400" viewBox="0 0 20 20" fill="currentColor">
            <path fillRule="evenodd" d="M5.23 7.21a.75.75 0 011.06.02L10 11.06l3.71-3.83a.75.75 0 111.08 1.04l-4.25 4.39a.75.75 0 01-1.08 0L5.21 8.27a.75.75 0 01.02-1.06z" clipRule="evenodd" />
          </svg>
          <select
            aria-label="Country calling code"
            value={value.country}
            disabled={disabled}
            onChange={(e) => onChange({ country: e.target.value as PhoneValue['country'], national: value.national })}
            className="absolute inset-0 h-full w-full cursor-pointer opacity-0"
          >
            <optgroup label="Popular">{popular.map(renderOption)}</optgroup>
            <optgroup label="All countries">{rest.map(renderOption)}</optgroup>
          </select>
        </div>
        <input
          id={inputId}
          type="tel"
          inputMode="tel"
          autoComplete="tel-national"
          value={value.national}
          onChange={handleNumber}
          onBlur={onBlur}
          disabled={disabled}
          required={required}
          placeholder={value.country === 'GB' ? '7911 123456' : value.country === 'ZW' ? '77 123 4567' : 'Phone number'}
          aria-invalid={!!error}
          aria-describedby={error ? `${inputId}-error` : helpText ? `${inputId}-help` : undefined}
          className="min-w-0 flex-1 border-0 bg-transparent px-3 text-base text-neutral-900 placeholder:text-neutral-400 focus:outline-none focus:ring-0"
        />
      </div>
      {error && (
        <p id={`${inputId}-error`} className="mt-1 text-sm text-error-500" role="alert">
          {error}
        </p>
      )}
      {helpText && !error && (
        <p id={`${inputId}-help`} className="mt-1 text-sm text-neutral-500">
          {helpText}
        </p>
      )}
    </div>
  );
}

export default PhoneInput;
