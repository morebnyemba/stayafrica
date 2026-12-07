import { View, Text, TouchableOpacity, ScrollView, TextInput, Platform, ActivityIndicator, KeyboardAvoidingView } from 'react-native';
import { useState, useEffect } from 'react';
import { PhoneField } from '@/components/forms/PhoneField';
import { CountryField } from '@/components/forms/CountryField';
import { getApiErrorMessage, getApiFieldErrors } from '@/services/api-client';
import { checkPhone, splitE164, type PhoneValue } from '@/utils/phone';
import { findCountryByName, guessCountryCode } from '@/utils/country-data';
import { useSafeAreaInsets } from 'react-native-safe-area-context';
import { useAuth } from '@/context/auth-context';
import { useRouter } from 'expo-router';
import { Ionicons } from '@expo/vector-icons';
import { LinearGradient } from 'expo-linear-gradient';
import { AppDialog, AppDialogAction } from '@/components/common/AppDialog';

interface InputFieldProps {
  icon: keyof typeof Ionicons.glyphMap;
  label: string;
  value: string;
  onChangeText: (text: string) => void;
  placeholder: string;
  keyboardType?: string;
  editable?: boolean;
}

const InputField = ({ 
  icon, 
  label, 
  value, 
  onChangeText, 
  placeholder,
  keyboardType = 'default',
  editable = true,
}: InputFieldProps) => (
  <View className="mb-4">
    <Text className="text-sm font-medium text-forest mb-2">{label}</Text>
    <View className="flex-row items-center bg-white rounded-2xl border border-sand-300">
      <View className="pl-4">
        <Ionicons name={icon} size={20} color="#3A5C50" />
      </View>
      <TextInput
        value={value}
        onChangeText={onChangeText}
        placeholder={placeholder}
        keyboardType={keyboardType}
        editable={editable}
        className={`flex-1 px-4 py-4 text-forest ${!editable ? 'opacity-50' : ''}`}
        placeholderTextColor="#94a3b8"
      />
    </View>
  </View>
);

export default function EditProfileScreen() {
  const { user, updateProfile } = useAuth();
  const router = useRouter();
  const insets = useSafeAreaInsets();
  const [isLoading, setIsLoading] = useState(false);
  const [phone, setPhone] = useState<PhoneValue>({ country: guessCountryCode(), national: '' });
  const [fieldErrors, setFieldErrors] = useState<Record<string, string>>({});
  const [dialog, setDialog] = useState<{ visible: boolean; title: string; message: string; primaryAction: AppDialogAction }>({
    visible: false,
    title: '',
    message: '',
    primaryAction: { label: 'OK' },
  });

  const [formData, setFormData] = useState({
    first_name: '',
    last_name: '',
    email: '',
    country_of_residence: '',
  });

  const openDialog = (title: string, message: string, primaryAction: AppDialogAction = { label: 'OK' }) => {
    setDialog({ visible: true, title, message, primaryAction });
  };

  // Sync form data when user data loads
  useEffect(() => {
    if (user) {
      setFormData({
        first_name: user.first_name || '',
        last_name: user.last_name || '',
        email: user.email || '',
        country_of_residence: user.country_of_residence || '',
      });
      setPhone(splitE164(user.phone_number, findCountryByName(user.country_of_residence)?.code ?? guessCountryCode()));
    }
  }, [user]);

  const handleUpdateProfile = async () => {
    const errs: Record<string, string> = {};
    let phoneNumber = '';
    if (phone.national.trim()) {
      const check = checkPhone(phone);
      if (check.valid) phoneNumber = check.e164;
      else errs.phone_number = check.error;
    }
    if (!formData.first_name.trim()) errs.first_name = 'First name is required';
    if (!formData.last_name.trim()) errs.last_name = 'Last name is required';
    setFieldErrors(errs);
    if (Object.keys(errs).length) return;

    setIsLoading(true);
    try {
      await updateProfile({
        first_name: formData.first_name.trim(),
        last_name: formData.last_name.trim(),
        phone_number: phoneNumber,
        phone_country: phone.country,
        country_of_residence: formData.country_of_residence,
      });
      openDialog('Saved', 'Your profile has been updated.', { label: 'OK', onPress: () => router.back() });
    } catch (error: any) {
      const apiFieldErrors = getApiFieldErrors(error);
      if (Object.keys(apiFieldErrors).length) setFieldErrors(apiFieldErrors);
      openDialog('Couldn’t save', getApiErrorMessage(error, 'Failed to update profile'));
    } finally {
      setIsLoading(false);
    }
  };

  return (
    <>
      <KeyboardAvoidingView 
        behavior={Platform.OS === 'ios' ? 'padding' : 'height'}
        className="flex-1"
      >
        <ScrollView 
          className="flex-1 bg-sand-100" 
          showsVerticalScrollIndicator={false}
          keyboardShouldPersistTaps="handled"
          contentContainerStyle={{
            flexGrow: 1,
            paddingTop: insets.top + 20,
            paddingBottom: insets.bottom + 40,
          }}
        >
      {/* Header */}
      <LinearGradient
        colors={['#122F26', '#1d392f', '#2d4a40']}
        start={{ x: 0, y: 0 }}
        end={{ x: 1, y: 1 }}
        className="px-4 pb-8"
        style={{ paddingTop: Platform.OS === 'ios' ? 50 : 35 }}
      >
        {/* Top Navigation */}
        <View className="flex-row items-center justify-between mb-6">
          <TouchableOpacity
            onPress={() => router.back()}
            className="w-10 h-10 rounded-xl items-center justify-center"
            style={{ backgroundColor: 'rgba(255, 255, 255, 0.15)' }}
          >
            <Ionicons name="arrow-back" size={24} color="#fff" />
          </TouchableOpacity>

          <Text className="text-xl font-bold text-white">Edit Profile</Text>

          <View className="w-10" />
        </View>

        {/* Avatar */}
        <View className="items-center">
          <View className="w-24 h-24 rounded-full bg-gold items-center justify-center">
            <Text className="text-4xl font-bold text-forest">
              {user?.first_name?.[0]?.toUpperCase() || 'U'}
              {user?.last_name?.[0]?.toUpperCase() || ''}
            </Text>
          </View>
          <TouchableOpacity className="mt-2 flex-row items-center">
            <Ionicons name="camera-outline" size={16} color="#D9B168" />
            <Text className="text-gold ml-1 text-sm">Change Photo</Text>
          </TouchableOpacity>
        </View>
      </LinearGradient>

      {/* Form */}
      <View className="px-4 pt-6 -mt-4">
        <View className="bg-white rounded-3xl p-5" style={{
          shadowColor: '#122F26',
          shadowOffset: { width: 0, height: 4 },
          shadowOpacity: 0.08,
          shadowRadius: 12,
          elevation: 4,
        }}>
          <Text className="text-lg font-bold text-forest mb-4">Personal Information</Text>

          <InputField
            icon="person-outline"
            label="First Name"
            value={formData.first_name}
            onChangeText={(text: string) => setFormData({ ...formData, first_name: text })}
            placeholder="Enter your first name"
          />

          <InputField
            icon="person-outline"
            label="Last Name"
            value={formData.last_name}
            onChangeText={(text: string) => setFormData({ ...formData, last_name: text })}
            placeholder="Enter your last name"
          />

          <InputField
            icon="mail-outline"
            label="Email Address"
            value={formData.email}
            placeholder="Enter your email"
            keyboardType="email-address"
            editable={false}
          />

          <PhoneField
            label="Phone Number"
            value={phone}
            onChange={(v) => {
              setPhone(v);
              setFieldErrors((prev) => ({ ...prev, phone_number: '' }));
            }}
            error={fieldErrors.phone_number}
          />

          <CountryField
            label="Country of Residence"
            value={formData.country_of_residence}
            onChange={(name) => setFormData({ ...formData, country_of_residence: name })}
            error={fieldErrors.country_of_residence}
          />
        </View>

        {/* Save Button */}
        <TouchableOpacity
          onPress={handleUpdateProfile}
          disabled={isLoading}
          className="mt-6 mb-8"
        >
          <LinearGradient
            colors={isLoading ? ['#94a3b8', '#94a3b8'] : ['#D9B168', '#bea04f']}
            className="py-4 rounded-2xl flex-row items-center justify-center"
            style={{
              shadowColor: '#D9B168',
              shadowOffset: { width: 0, height: 4 },
              shadowOpacity: 0.3,
              shadowRadius: 8,
              elevation: 5,
            }}
          >
            {isLoading ? (
              <ActivityIndicator color="#fff" />
            ) : (
              <>
                <Ionicons name="checkmark-circle-outline" size={22} color="#122F26" />
                <Text className="text-forest font-bold ml-2 text-base">Save Changes</Text>
              </>
            )}
          </LinearGradient>
        </TouchableOpacity>

        {/* Cancel Button */}
        <TouchableOpacity
          onPress={() => router.back()}
          className="mb-8"
        >
          <View className="py-4 rounded-2xl border-2 border-forest items-center justify-center">
            <Text className="text-forest font-bold text-base">Cancel</Text>
          </View>
        </TouchableOpacity>
        </View>
        </ScrollView>
      </KeyboardAvoidingView>
      <AppDialog
        visible={dialog.visible}
        title={dialog.title}
        message={dialog.message}
        primaryAction={dialog.primaryAction}
        onRequestClose={() => setDialog((prev) => ({ ...prev, visible: false }))}
      />
    </>
  );
}
