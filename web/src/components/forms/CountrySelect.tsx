'use client';

import React, { useId, useMemo } from 'react';
import { cn } from '@/lib/utils';
import { countriesForPicker, findCountryByName, type CountryOption } from '@/lib/country-data';

const fieldClass =
  'h-11 w-full rounded-lg border-2 bg-white px-3 text-base text-neutral-900 transition-colors focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-offset-2 disabled:cursor-not-allowed disabled:bg-neutral-100';

interface CountrySelectProps {
  label?: string;
  /** Country *name* as stored by the API (e.g. "United Kingdom") */
  value: string;
  onChange: (name: string, country?: CountryOption) => void;
  error?: string;
  helpText?: string;
  required?: boolean;
  disabled?: boolean;
  /** Limit to these ISO codes (e.g. host markets) */
  restrictTo?: readonly string[];
  placeholder?: string;
  id?: string;
  className?: string;
}

/**
 * Full, native country picker. A native <select> gives keyboard type-ahead,
 * screen-reader support and the OS picker on phones for free.
 */
export function CountrySelect({
  label = 'Country',
  value,
  onChange,
  error,
  helpText,
  required,
  disabled,
  restrictTo,
  placeholder = 'Select a country',
  id,
  className,
}: CountrySelectProps) {
  const autoId = useId();
  const inputId = id || autoId;
  const { popular, rest } = useMemo(() => countriesForPicker(restrictTo), [restrictTo]);
  // Normalise legacy values ("UK", "Czechia") to the canonical option name.
  const selected = findCountryByName(value)?.name ?? value;

  const handleChange = (e: React.ChangeEvent<HTMLSelectElement>) => {
    const name = e.target.value;
    onChange(name, findCountryByName(name));
  };

  const renderOption = (c: CountryOption) => (
    <option key={c.code} value={c.name}>
      {c.flag} {c.name}
    </option>
  );

  return (
    <div className={cn('w-full', className)}>
      {label && (
        <label htmlFor={inputId} className="mb-2 block text-sm font-medium text-neutral-700">
          {label}
          {required && <span className="ml-1 text-error-500">*</span>}
        </label>
      )}
      <select
        id={inputId}
        value={selected}
        onChange={handleChange}
        required={required}
        disabled={disabled}
        aria-invalid={!!error}
        aria-describedby={error ? `${inputId}-error` : helpText ? `${inputId}-help` : undefined}
        autoComplete="country-name"
        className={cn(
          fieldClass,
          error
            ? 'border-error-500 focus-visible:ring-error-500'
            : 'border-neutral-300 focus-visible:border-primary-500 focus-visible:ring-primary-500',
          !selected && 'text-neutral-400',
        )}
      >
        <option value="" disabled>
          {placeholder}
        </option>
        {popular.length > 0 && <optgroup label="Popular">{popular.map(renderOption)}</optgroup>}
        {popular.length > 0 ? (
          <optgroup label="All countries">{rest.map(renderOption)}</optgroup>
        ) : (
          rest.map(renderOption)
        )}
        {/* Keep an unknown legacy value selectable instead of silently blanking it */}
        {selected && !findCountryByName(selected) && <option value={selected}>{selected}</option>}
      </select>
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

export default CountrySelect;
