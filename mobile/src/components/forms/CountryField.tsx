import { useState } from 'react';
import { Pressable, Text, View } from 'react-native';
import { Ionicons } from '@expo/vector-icons';
import { findCountryByName, type CountryOption } from '@/utils/country-data';
import { CountryPickerModal } from './CountryPickerModal';

interface CountryFieldProps {
  label?: string;
  /** Country name as stored by the API, e.g. "United Kingdom" */
  value: string;
  onChange: (name: string, country: CountryOption) => void;
  error?: string;
  restrictTo?: readonly string[];
  editable?: boolean;
}

/** Tappable field that opens the searchable full country list. */
export function CountryField({
  label = 'Country',
  value,
  onChange,
  error,
  restrictTo,
  editable = true,
}: CountryFieldProps) {
  const [open, setOpen] = useState(false);
  const country = findCountryByName(value);

  return (
    <View className="mb-5">
      <Text className="mb-2 text-sm font-semibold text-forest">{label}</Text>
      <Pressable
        onPress={() => editable && setOpen(true)}
        accessibilityRole="button"
        accessibilityLabel={`${label}: ${value || 'not selected'}. Change`}
        className={`flex-row items-center rounded-xl border-2 bg-white px-4 py-4 ${
          error ? 'border-red-400' : 'border-sand-200'
        }`}
      >
        {country && <Text className="mr-2 text-xl">{country.flag}</Text>}
        <Text className={`flex-1 text-base ${value ? 'text-forest' : 'text-sand-400'}`}>
          {country?.name ?? (value || 'Select a country')}
        </Text>
        <Ionicons name="chevron-down" size={20} color="#94a3b8" />
      </Pressable>
      {error ? (
        <View className="mt-2 flex-row items-center">
          <Ionicons name="alert-circle" size={16} color="#ef4444" />
          <Text className="ml-1 text-sm text-red-500">{error}</Text>
        </View>
      ) : null}
      <CountryPickerModal
        visible={open}
        title={label}
        selectedCode={country?.code}
        restrictTo={restrictTo}
        onSelect={(c) => onChange(c.name, c)}
        onClose={() => setOpen(false)}
      />
    </View>
  );
}

export default CountryField;
