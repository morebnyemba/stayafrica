import { useMemo, useRef, useState } from 'react';
import {
  ActivityIndicator,
  Image,
  KeyboardAvoidingView,
  Platform,
  Pressable,
  ScrollView,
  Text,
  TextInput,
  TouchableOpacity,
  View,
  type TextInputProps,
} from 'react-native';
import { LinearGradient } from 'expo-linear-gradient';
import { useSafeAreaInsets } from 'react-native-safe-area-context';
import { useLocalSearchParams, useRouter } from 'expo-router';
import { Ionicons } from '@expo/vector-icons';
import AsyncStorage from '@react-native-async-storage/async-storage';
import { useAuth } from '@/context/auth-context';
import { AppDialog } from '@/components/common/AppDialog';
import { PhoneField } from '@/components/forms/PhoneField';
import { CountryField } from '@/components/forms/CountryField';
import { getApiErrorMessage, getApiFieldErrors } from '@/services/api-client';
import { checkPhone, type PhoneValue } from '@/utils/phone';
import { findCountryByCode, guessCountryCode } from '@/utils/country-data';

type Role = 'guest' | 'host';
type Field = 'first_name' | 'last_name' | 'email' | 'phone_number' | 'country_of_residence' | 'password';

/** Mirrors the backend's Django validators (length + not all digits). */
const PASSWORD_RULES = [
  { id: 'length', label: '8+ characters', test: (p: string) => p.length >= 8 },
  { id: 'numeric', label: 'Not only numbers', test: (p: string) => p.length > 0 && !/^\d+$/.test(p) },
];

// Defined at module level so inputs are never re-mounted while typing
// (which would dismiss the keyboard after every keystroke).
function LabeledInput({
  label,
  error,
  right,
  inputRef,
  ...props
}: TextInputProps & { label: string; error?: string; right?: React.ReactNode; inputRef?: React.Ref<TextInput> }) {
  const [focused, setFocused] = useState(false);
  return (
    <View className="mb-5">
      <Text className="mb-2 text-sm font-semibold text-forest">{label}</Text>
      <View
        className={`flex-row items-center rounded-xl border-2 bg-white px-4 ${
          error ? 'border-red-400' : focused ? 'border-gold' : 'border-sand-200'
        }`}
      >
        <TextInput
          ref={inputRef}
          className="flex-1 py-4 text-base text-forest"
          placeholderTextColor="#94a3b8"
          accessibilityLabel={label}
          {...props}
          onFocus={(e) => {
            setFocused(true);
            props.onFocus?.(e);
          }}
          onBlur={(e) => {
            setFocused(false);
            props.onBlur?.(e);
          }}
        />
        {right}
      </View>
      {error ? (
        <View className="mt-2 flex-row items-center">
          <Ionicons name="alert-circle" size={16} color="#ef4444" />
          <Text className="ml-1 flex-1 text-sm text-red-500">{error}</Text>
        </View>
      ) : null}
    </View>
  );
}

export default function RegisterScreen() {
  const { register } = useAuth();
  const router = useRouter();
  const insets = useSafeAreaInsets();
  const params = useLocalSearchParams<{ role?: string }>();

  const initialCountry = useMemo(() => guessCountryCode(), []);
  const [role, setRole] = useState<Role>(params.role === 'host' ? 'host' : 'guest');
  const [form, setForm] = useState({
    first_name: '',
    last_name: '',
    email: '',
    password: '',
    country_of_residence: findCountryByCode(initialCountry)?.name ?? '',
  });
  const [phone, setPhone] = useState<PhoneValue>({ country: initialCountry, national: '' });
  const [countryTouched, setCountryTouched] = useState(false);
  const [showPassword, setShowPassword] = useState(false);
  const [errors, setErrors] = useState<Partial<Record<Field, string>>>({});
  const [loading, setLoading] = useState(false);
  const [dialog, setDialog] = useState<{ visible: boolean; title: string; message: string }>({
    visible: false,
    title: '',
    message: '',
  });

  const lastNameRef = useRef<TextInput>(null);
  const emailRef = useRef<TextInput>(null);

  const update = (field: keyof typeof form, value: string) => {
    setForm((prev) => ({ ...prev, [field]: value }));
    if (errors[field as Field]) setErrors((prev) => ({ ...prev, [field]: undefined }));
  };

  const handlePhoneChange = (next: PhoneValue) => {
    setPhone(next);
    if (errors.phone_number) setErrors((prev) => ({ ...prev, phone_number: undefined }));
    // Keep residence in step with the dial code until the user picks one.
    if (!countryTouched && next.country !== phone.country) {
      const c = findCountryByCode(next.country);
      if (c) setForm((prev) => ({ ...prev, country_of_residence: c.name }));
    }
  };

  const validate = () => {
    const next: Partial<Record<Field, string>> = {};
    if (form.first_name.trim().length < 2) next.first_name = 'Enter your first name';
    if (form.last_name.trim().length < 2) next.last_name = 'Enter your last name';
    if (!/^\S+@\S+\.\S+$/.test(form.email.trim())) next.email = 'Enter a valid email address';
    const phoneCheck = checkPhone(phone);
    if (!phoneCheck.valid) next.phone_number = phoneCheck.error;
    if (!form.country_of_residence) next.country_of_residence = 'Select your country';
    const failed = PASSWORD_RULES.find((r) => !r.test(form.password));
    if (failed) next.password = form.password ? `Password must have: ${failed.label.toLowerCase()}` : 'Create a password';
    setErrors(next);
    return { ok: Object.keys(next).length === 0, e164: phoneCheck.valid ? phoneCheck.e164 : undefined };
  };

  const handleRegister = async () => {
    if (loading) return;
    const { ok, e164 } = validate();
    if (!ok || !e164) return;

    setLoading(true);
    try {
      await register({
        email: form.email.trim().toLowerCase(),
        password: form.password,
        first_name: form.first_name.trim(),
        last_name: form.last_name.trim(),
        phone_number: e164,
        phone_country: phone.country,
        country_of_residence: form.country_of_residence,
        role,
      });

      const saved = await AsyncStorage.getItem('auth_redirect');
      if (saved) {
        await AsyncStorage.removeItem('auth_redirect');
        try {
          const dest = JSON.parse(saved);
          if (dest?.pathname) {
            router.replace({ pathname: dest.pathname, params: dest.params });
            return;
          }
        } catch {
          // ignore malformed redirect
        }
      }
      router.replace(role === 'host' ? '/(tabs)/host' : '/(tabs)/dashboard');
    } catch (error: any) {
      const fieldErrors = getApiFieldErrors(error);
      if (Object.keys(fieldErrors).length) {
        setErrors(fieldErrors as Partial<Record<Field, string>>);
      } else {
        setDialog({
          visible: true,
          title: 'Couldn’t create your account',
          message: getApiErrorMessage(error, 'Please check your details and try again.'),
        });
      }
    } finally {
      setLoading(false);
    }
  };

  return (
    <View className="flex-1 bg-sand-100">
      <LinearGradient
        colors={['#122F26', '#1d4a3d', '#F4F1EA']}
        locations={[0, 0.25, 0.5]}
        style={{ position: 'absolute', top: 0, left: 0, right: 0, bottom: 0 }}
      />

      <KeyboardAvoidingView behavior={Platform.OS === 'ios' ? 'padding' : undefined} className="flex-1">
        <ScrollView
          contentContainerStyle={{ flexGrow: 1, paddingTop: insets.top + 10, paddingBottom: insets.bottom + 24 }}
          showsVerticalScrollIndicator={false}
          keyboardShouldPersistTaps="handled"
        >
          <View className="flex-1 px-6">
            <View className="mb-4 flex-row items-center">
              <TouchableOpacity
                onPress={() => router.back()}
                accessibilityRole="button"
                accessibilityLabel="Back"
                className="h-10 w-10 items-center justify-center rounded-full bg-white/20"
              >
                <Ionicons name="chevron-back" size={24} color="#fff" />
              </TouchableOpacity>
              <View className="mr-10 flex-1 items-center">
                <Image source={require('@/../assets/logo.png')} style={{ width: 50, height: 50 }} resizeMode="contain" />
              </View>
            </View>

            <Text className="text-center text-3xl font-black tracking-tight text-white">Create your account</Text>
            <Text className="mb-6 mt-1 text-center text-base text-white/80">It takes less than a minute</Text>

            <View
              className="mb-6 rounded-3xl bg-sand-50 p-6"
              style={{ shadowColor: '#000', shadowOffset: { width: 0, height: 10 }, shadowOpacity: 0.1, shadowRadius: 20, elevation: 8 }}
            >
              {/* Role */}
              <View className="mb-6 flex-row rounded-xl bg-sand-200/60 p-1" accessibilityRole="radiogroup">
                {([
                  { value: 'guest', label: 'Book stays', icon: 'airplane-outline' },
                  { value: 'host', label: 'Host property', icon: 'home-outline' },
                ] as const).map((opt) => {
                  const active = role === opt.value;
                  return (
                    <Pressable
                      key={opt.value}
                      onPress={() => setRole(opt.value)}
                      accessibilityRole="radio"
                      accessibilityState={{ checked: active }}
                      className={`flex-1 flex-row items-center justify-center rounded-lg py-3 ${active ? 'bg-white' : ''}`}
                      style={active ? { elevation: 2, shadowColor: '#000', shadowOpacity: 0.08, shadowRadius: 4, shadowOffset: { width: 0, height: 1 } } : undefined}
                    >
                      <Ionicons name={opt.icon} size={18} color={active ? '#122F26' : '#94a3b8'} />
                      <Text className={`ml-2 font-semibold ${active ? 'text-forest' : 'text-sand-500'}`}>{opt.label}</Text>
                    </Pressable>
                  );
                })}
              </View>

              <View className="flex-row gap-3">
                <View className="flex-1">
                  <LabeledInput
                    label="First name"
                    value={form.first_name}
                    onChangeText={(v) => update('first_name', v)}
                    error={errors.first_name}
                    autoCapitalize="words"
                    textContentType="givenName"
                    autoComplete="given-name"
                    returnKeyType="next"
                    onSubmitEditing={() => lastNameRef.current?.focus()}
                    editable={!loading}
                  />
                </View>
                <View className="flex-1">
                  <LabeledInput
                    inputRef={lastNameRef}
                    label="Last name"
                    value={form.last_name}
                    onChangeText={(v) => update('last_name', v)}
                    error={errors.last_name}
                    autoCapitalize="words"
                    textContentType="familyName"
                    autoComplete="family-name"
                    returnKeyType="next"
                    onSubmitEditing={() => emailRef.current?.focus()}
                    editable={!loading}
                  />
                </View>
              </View>

              <LabeledInput
                inputRef={emailRef}
                label="Email"
                value={form.email}
                onChangeText={(v) => update('email', v)}
                error={errors.email}
                placeholder="you@example.com"
                keyboardType="email-address"
                autoCapitalize="none"
                autoCorrect={false}
                textContentType="emailAddress"
                autoComplete="email"
                editable={!loading}
              />

              <PhoneField
                value={phone}
                onChange={handlePhoneChange}
                error={errors.phone_number}
                helpText="Tap the flag to choose your country code."
                editable={!loading}
              />

              <CountryField
                label="Country of residence"
                value={form.country_of_residence}
                onChange={(name) => {
                  setCountryTouched(true);
                  update('country_of_residence', name);
                }}
                error={errors.country_of_residence}
                editable={!loading}
              />

              <LabeledInput
                label="Password"
                value={form.password}
                onChangeText={(v) => update('password', v)}
                error={errors.password}
                placeholder="Create a password"
                secureTextEntry={!showPassword}
                autoCapitalize="none"
                autoCorrect={false}
                textContentType="newPassword"
                autoComplete="password-new"
                returnKeyType="done"
                onSubmitEditing={handleRegister}
                editable={!loading}
                right={
                  <Pressable
                    onPress={() => setShowPassword((v) => !v)}
                    accessibilityRole="button"
                    accessibilityLabel={showPassword ? 'Hide password' : 'Show password'}
                    hitSlop={10}
                  >
                    <Ionicons name={showPassword ? 'eye-outline' : 'eye-off-outline'} size={22} color="#94a3b8" />
                  </Pressable>
                }
              />
              <View className="-mt-3 mb-5 flex-row flex-wrap">
                {PASSWORD_RULES.map((rule) => {
                  const met = rule.test(form.password);
                  return (
                    <View key={rule.id} className="mr-4 flex-row items-center">
                      <Ionicons name={met ? 'checkmark-circle' : 'ellipse-outline'} size={14} color={met ? '#16a34a' : '#94a3b8'} />
                      <Text className={`ml-1 text-xs ${met ? 'text-green-700' : 'text-sand-500'}`}>{rule.label}</Text>
                    </View>
                  );
                })}
              </View>

              {role === 'host' && (
                <Text className="mb-4 text-xs text-sand-600">
                  You can live anywhere. Listings are currently available in Zimbabwe, South Africa, Botswana, Namibia and Zambia.
                </Text>
              )}

              <TouchableOpacity onPress={handleRegister} disabled={loading} activeOpacity={0.9} accessibilityRole="button">
                <LinearGradient
                  colors={loading ? ['#e5d9c3', '#d4c4a8'] : ['#D9B168', '#c9a158']}
                  start={{ x: 0, y: 0 }}
                  end={{ x: 1, y: 0 }}
                  style={{ paddingVertical: 16, borderRadius: 12 }}
                >
                  {loading ? (
                    <ActivityIndicator size="small" color="#122F26" />
                  ) : (
                    <Text className="text-center text-base font-bold text-forest">
                      {role === 'host' ? 'Create host account' : 'Create account'}
                    </Text>
                  )}
                </LinearGradient>
              </TouchableOpacity>
            </View>

            <View className="items-center">
              <Text className="mb-2 text-sm text-forest/70">Already have an account?</Text>
              <TouchableOpacity onPress={() => router.back()} activeOpacity={0.7} className="rounded-full bg-forest/10 px-6 py-2">
                <Text className="text-base font-bold text-forest">Sign in instead</Text>
              </TouchableOpacity>
            </View>
          </View>
        </ScrollView>
      </KeyboardAvoidingView>

      <AppDialog
        visible={dialog.visible}
        title={dialog.title}
        message={dialog.message}
        primaryAction={{ label: 'OK' }}
        onRequestClose={() => setDialog((prev) => ({ ...prev, visible: false }))}
      />
    </View>
  );
}
