import { parsePhoneNumberFromString } from 'libphonenumber-js';

export function validateEmail(email: string): { isValid: boolean; error?: string } {
  const emailRegex = /^[^\s@]+@[^\s@]+\.[^\s@]+$/;
  if (!emailRegex.test(email)) {
    return { isValid: false, error: 'Please enter a valid email address' };
  }
  return { isValid: true };
}

export function validatePassword(password: string): { isValid: boolean; error?: string } {
  if (password.length < 8) {
    return { isValid: false, error: 'Password must be at least 8 characters long' };
  }
  if (!/[A-Z]/.test(password)) {
    return { isValid: false, error: 'Password must contain at least one uppercase letter' };
  }
  if (!/[a-z]/.test(password)) {
    return { isValid: false, error: 'Password must contain at least one lowercase letter' };
  }
  if (!/[0-9]/.test(password)) {
    return { isValid: false, error: 'Password must contain at least one number' };
  }
  return { isValid: true };
}

export function validatePhoneNumber(phone: string): { isValid: boolean; error?: string } {
  // International numbers in any common format (spaces, dashes, brackets).
  // For forms, prefer <PhoneInput> + checkPhone() from '@/lib/phone'.
  const parsed = parsePhoneNumberFromString(phone.trim().replace(/^00/, '+'));
  if (!parsed || !parsed.isValid()) {
    return { isValid: false, error: 'Please enter a valid phone number including the country code' };
  }
  return { isValid: true };
}
