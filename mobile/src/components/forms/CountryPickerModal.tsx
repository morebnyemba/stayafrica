import { useMemo, useState } from 'react';
import { FlatList, Modal, Pressable, Text, TextInput, View } from 'react-native';
import { useSafeAreaInsets } from 'react-native-safe-area-context';
import { Ionicons } from '@expo/vector-icons';
import { countriesForPicker, type CountryOption } from '@/utils/country-data';

interface CountryPickerModalProps {
  visible: boolean;
  title?: string;
  /** Show "+44" next to each country (for phone dial codes) */
  showDialCode?: boolean;
  selectedCode?: string;
  restrictTo?: readonly string[];
  onSelect: (country: CountryOption) => void;
  onClose: () => void;
}

type Row = { type: 'header'; label: string } | { type: 'country'; country: CountryOption };

const ROW_HEIGHT = 52;

/**
 * Full-screen, searchable list of every country. Search matches the name,
 * ISO code ("GB") or dial code ("44" / "+44").
 */
export function CountryPickerModal({
  visible,
  title = 'Select country',
  showDialCode = false,
  selectedCode,
  restrictTo,
  onSelect,
  onClose,
}: CountryPickerModalProps) {
  const insets = useSafeAreaInsets();
  const [query, setQuery] = useState('');

  const rows = useMemo<Row[]>(() => {
    const { popular, rest } = countriesForPicker(restrictTo);
    const q = query.trim().toLowerCase().replace(/^\+/, '');
    if (q) {
      const all = [...popular, ...rest];
      return all
        .filter(
          (c) =>
            c.name.toLowerCase().includes(q) ||
            c.code.toLowerCase() === q ||
            (showDialCode && c.dialCode.startsWith(q)),
        )
        .map((country) => ({ type: 'country' as const, country }));
    }
    const out: Row[] = [];
    if (popular.length) {
      out.push({ type: 'header', label: 'Popular' });
      popular.forEach((country) => out.push({ type: 'country', country }));
      out.push({ type: 'header', label: 'All countries' });
    }
    rest.forEach((country) => out.push({ type: 'country', country }));
    return out;
  }, [query, restrictTo, showDialCode]);

  const close = () => {
    setQuery('');
    onClose();
  };

  return (
    <Modal visible={visible} animationType="slide" presentationStyle="pageSheet" onRequestClose={close}>
      <View className="flex-1 bg-white" style={{ paddingTop: insets.top > 20 ? 8 : insets.top + 8 }}>
        <View className="flex-row items-center justify-between px-4 pb-3">
          <Text className="text-lg font-bold text-forest">{title}</Text>
          <Pressable onPress={close} accessibilityRole="button" accessibilityLabel="Close" hitSlop={12}>
            <Ionicons name="close" size={26} color="#122F26" />
          </Pressable>
        </View>

        <View className="mx-4 mb-2 flex-row items-center rounded-xl bg-sand-100 px-3">
          <Ionicons name="search" size={18} color="#94a3b8" />
          <TextInput
            className="ml-2 flex-1 py-3 text-base text-forest"
            placeholder={showDialCode ? 'Search country or code' : 'Search country'}
            placeholderTextColor="#94a3b8"
            value={query}
            onChangeText={setQuery}
            autoCorrect={false}
            autoCapitalize="none"
            clearButtonMode="while-editing"
            returnKeyType="search"
          />
        </View>

        <FlatList
          data={rows}
          keyboardShouldPersistTaps="handled"
          keyExtractor={(row, i) => (row.type === 'header' ? `h-${row.label}` : `${row.country.code}-${i}`)}
          initialNumToRender={20}
          windowSize={10}
          contentContainerStyle={{ paddingBottom: insets.bottom + 16 }}
          ListEmptyComponent={
            <Text className="px-4 py-8 text-center text-sand-500">No countries match “{query}”.</Text>
          }
          renderItem={({ item }) => {
            if (item.type === 'header') {
              return (
                <Text className="bg-sand-50 px-4 py-2 text-xs font-semibold uppercase tracking-wide text-sand-500">
                  {item.label}
                </Text>
              );
            }
            const { country } = item;
            const selected = country.code === selectedCode;
            return (
              <Pressable
                onPress={() => {
                  onSelect(country);
                  close();
                }}
                accessibilityRole="button"
                accessibilityState={{ selected }}
                accessibilityLabel={`${country.name}${showDialCode ? `, plus ${country.dialCode}` : ''}`}
                style={{ height: ROW_HEIGHT }}
                className={`flex-row items-center px-4 ${selected ? 'bg-gold/10' : ''}`}
              >
                <Text className="mr-3 text-2xl">{country.flag}</Text>
                <Text className="flex-1 text-base text-forest" numberOfLines={1}>
                  {country.name}
                </Text>
                {showDialCode && <Text className="mr-2 text-base text-sand-500">+{country.dialCode}</Text>}
                {selected && <Ionicons name="checkmark" size={20} color="#3A5C50" />}
              </Pressable>
            );
          }}
        />
      </View>
    </Modal>
  );
}

export default CountryPickerModal;
