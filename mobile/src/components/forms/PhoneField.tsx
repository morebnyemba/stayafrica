import { useState } from 'react';
import { Pressable, Text, TextInput, View } from 'react-native';
import { Ionicons } from '@expo/vector-icons';
import { parsePhoneNumberFromString } from 'libphonenumber-js';
import { findCountryByCode } from '@/utils/country-data';
import { formatAsYouType, type PhoneValue } from '@/utils/phone';
import { CountryPickerModal } from './CountryPickerModal';

interface PhoneFieldProps {
  label?: string;
  value: PhoneValue;
  onChange: (value: PhoneValue) => void;
  error?: string;
  helpText?: string;
  editable?: boolean;
}

/** Country dial-code picker (every country, searchable) + phone number input. */
export function PhoneField({
  label = 'Phone number',
  value,
  onChange,
  error,
  helpText,
  editable = true,
}: PhoneFieldProps) {
  const [pickerOpen, setPickerOpen] = useState(false);
  const [focused, setFocused] = useState(false);
  const country = findCountryByCode(value.country);

  const handleText = (typed: string) => {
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

  const border = error ? 'border-red-400' : focused ? 'border-gold' : 'border-sand-200';

  return (
    <View className="mb-5">
      <Text className="mb-2 text-sm font-semibold text-forest">{label}</Text>
      <View className={`flex-row items-center rounded-xl border-2 bg-white ${border}`}>
        <Pressable
          onPress={() => editable && setPickerOpen(true)}
          accessibilityRole="button"
          accessibilityLabel={`Country code ${country?.name ?? ''} plus ${country?.dialCode ?? ''}. Change`}
          className="flex-row items-center border-r border-sand-200 px-3 py-4"
        >
          <Text className="text-xl">{country?.flag}</Text>
          <Text className="ml-1.5 text-base font-medium text-forest">+{country?.dialCode}</Text>
          <Ionicons name="chevron-down" size={16} color="#94a3b8" style={{ marginLeft: 2 }} />
        </Pressable>
        <TextInput
          className="flex-1 px-3 py-4 text-base text-forest"
          value={value.national}
          onChangeText={handleText}
          onFocus={() => setFocused(true)}
          onBlur={() => setFocused(false)}
          placeholder={value.country === 'GB' ? '7911 123456' : value.country === 'ZW' ? '77 123 4567' : 'Phone number'}
          placeholderTextColor="#94a3b8"
          keyboardType="phone-pad"
          textContentType="telephoneNumber"
          autoComplete="tel"
          editable={editable}
          accessibilityLabel={label}
        />
      </View>
      {error ? (
        <View className="mt-2 flex-row items-center">
          <Ionicons name="alert-circle" size={16} color="#ef4444" />
          <Text className="ml-1 flex-1 text-sm text-red-500">{error}</Text>
        </View>
      ) : helpText ? (
        <Text className="mt-1.5 text-xs text-sand-500">{helpText}</Text>
      ) : null}

      <CountryPickerModal
        visible={pickerOpen}
        title="Country code"
        showDialCode
        selectedCode={value.country}
        onSelect={(c) => onChange({ country: c.code, national: value.national })}
        onClose={() => setPickerOpen(false)}
      />
    </View>
  );
}

export default PhoneField;
