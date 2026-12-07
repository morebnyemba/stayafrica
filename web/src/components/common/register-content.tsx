'use client';

import { useMemo, useState } from 'react';
import Link from 'next/link';
import { useSearchParams } from 'next/navigation';
import { Mail, Lock, User, Luggage, Home, Check } from 'lucide-react';
import { toast } from 'react-hot-toast';
import { useAuth, AuthError } from '@/store/auth-store';
import { Input, Button } from '@/components/ui';
import { CountrySelect } from '@/components/forms/CountrySelect';
import { PhoneInput } from '@/components/forms/PhoneInput';
import { validateEmail } from '@/lib/validation';
import { checkPhone, type PhoneValue } from '@/lib/phone';
import { findCountryByCode, guessCountryCode } from '@/lib/country-data';
import SocialAuthButtons from '@/components/auth/SocialAuthButtons';
import { AuthDivider } from '@/components/auth/AuthDivider';
import { AuthFooter } from '@/components/auth/AuthFooter';

type Role = 'guest' | 'host';
type FieldErrors = Partial<Record<'first_name' | 'last_name' | 'email' | 'phone_number' | 'country_of_residence' | 'password' | 'form', string>>;

function safeRedirect(searchParams: URLSearchParams): string {
  const redirect = searchParams.get('redirect');
  if (redirect && redirect.startsWith('/') && !redirect.startsWith('//') && !redirect.startsWith('/\\')) {
    return redirect;
  }
  return '/dashboard';
}

/**
 * Mirrors the backend's Django password validators (length + not all digits).
 * "Too common" / "too similar to your name" are checked server-side and shown
 * under the password field.
 */
const PASSWORD_RULES = [
  { id: 'length', label: 'At least 8 characters', test: (p: string) => p.length >= 8 },
  { id: 'numeric', label: 'Not only numbers', test: (p: string) => p.length > 0 && !/^\d+$/.test(p) },
];

export function RegisterContent() {
  const { register } = useAuth();
  const searchParams = useSearchParams();
  const redirectUrl = safeRedirect(searchParams);

  const initialCountry = useMemo(() => guessCountryCode(), []);
  const [role, setRole] = useState<Role>(searchParams.get('role') === 'host' ? 'host' : 'guest');
  const [form, setForm] = useState({
    first_name: '',
    last_name: '',
    email: '',
    password: '',
    country_of_residence: findCountryByCode(initialCountry)?.name ?? '',
  });
  const [phone, setPhone] = useState<PhoneValue>({ country: initialCountry, national: '' });
  // Until the user picks a residence explicitly, keep it in step with the phone country.
  const [countryTouched, setCountryTouched] = useState(false);
  const [errors, setErrors] = useState<FieldErrors>({});
  const [isLoading, setIsLoading] = useState(false);

  const update = (field: keyof typeof form, value: string) => {
    setForm((prev) => ({ ...prev, [field]: value }));
    if (errors[field]) setErrors((prev) => ({ ...prev, [field]: undefined }));
  };

  const handlePhoneChange = (next: PhoneValue) => {
    setPhone(next);
    if (errors.phone_number) setErrors((prev) => ({ ...prev, phone_number: undefined }));
    if (!countryTouched && next.country !== phone.country) {
      const c = findCountryByCode(next.country);
      if (c) setForm((prev) => ({ ...prev, country_of_residence: c.name }));
    }
  };

  const validate = (): { ok: boolean; e164?: string } => {
    const next: FieldErrors = {};
    if (form.first_name.trim().length < 2) next.first_name = 'Enter your first name';
    if (form.last_name.trim().length < 2) next.last_name = 'Enter your last name';
    if (!validateEmail(form.email.trim()).isValid) next.email = 'Enter a valid email address';
    const phoneCheck = checkPhone(phone);
    if (!phoneCheck.valid) next.phone_number = phoneCheck.error;
    if (!form.country_of_residence) next.country_of_residence = 'Select your country';
    const failed = PASSWORD_RULES.find((r) => !r.test(form.password));
    if (failed) next.password = form.password ? `Password must have: ${failed.label.toLowerCase()}` : 'Create a password';

    setErrors(next);
    if (Object.keys(next).length) {
      // Move focus to the first problem for keyboard / screen-reader users.
      requestAnimationFrame(() => {
        document.querySelector<HTMLElement>('[aria-invalid="true"]')?.focus();
      });
    }
    return { ok: Object.keys(next).length === 0, e164: phoneCheck.valid ? phoneCheck.e164 : undefined };
  };

  const handleSubmit = async (e: React.FormEvent) => {
    e.preventDefault();
    if (isLoading) return;
    const { ok, e164 } = validate();
    if (!ok || !e164) return;

    setIsLoading(true);
    try {
      await register({
        first_name: form.first_name.trim(),
        last_name: form.last_name.trim(),
        email: form.email.trim().toLowerCase(),
        password: form.password,
        phone_number: e164,
        phone_country: phone.country,
        country_of_residence: form.country_of_residence,
        role,
      });
      toast.success('Account created! Check your email to verify your address.');
      window.location.replace(redirectUrl);
    } catch (err) {
      if (err instanceof AuthError && Object.keys(err.fieldErrors).length) {
        setErrors({ ...(err.fieldErrors as FieldErrors), form: err.message });
      } else {
        setErrors({ form: err instanceof Error ? err.message : 'Registration failed. Please try again.' });
      }
    } finally {
      setIsLoading(false);
    }
  };

  const loginHref = redirectUrl !== '/dashboard' ? `/login?redirect=${encodeURIComponent(redirectUrl)}` : '/login';

  return (
    <div className="min-h-screen bg-gradient-to-br from-sand-100 via-secondary-50 to-primary-50 px-4 py-8 sm:px-6 sm:py-12 lg:px-8">
      <div className="mx-auto max-w-lg">
        <div className="mb-6 text-center">
          <Link href="/" className="inline-flex items-center justify-center">
            <img src="/logo.png" alt="StayAfrica" className="h-16 w-auto sm:h-20" />
          </Link>
        </div>

        <div className="rounded-2xl border border-primary-100 bg-white p-5 shadow-elevated sm:p-8">
          <h1 className="mb-1 text-center text-2xl font-bold text-primary-900 sm:text-3xl">Create your account</h1>
          <p className="mb-6 text-center text-sm text-primary-500">It takes less than a minute.</p>

          {/* Role */}
          <fieldset className="mb-6">
            <legend className="sr-only">I want to</legend>
            <div className="grid grid-cols-2 gap-2 rounded-xl bg-primary-50 p-1">
              {([
                { value: 'guest', label: 'Book stays', icon: Luggage },
                { value: 'host', label: 'Host my property', icon: Home },
              ] as const).map(({ value, label, icon: Icon }) => (
                <button
                  key={value}
                  type="button"
                  role="radio"
                  aria-checked={role === value}
                  onClick={() => setRole(value)}
                  className={`flex items-center justify-center gap-2 rounded-lg px-3 py-2.5 text-sm font-semibold transition ${
                    role === value ? 'bg-white text-secondary-700 shadow-sm' : 'text-primary-500 hover:text-primary-800'
                  }`}
                >
                  <Icon className="h-4 w-4" />
                  {label}
                </button>
              ))}
            </div>
            {role === 'host' && (
              <p className="mt-2 text-xs text-primary-500">
                You can live anywhere — listings are currently available in Zimbabwe, South Africa, Botswana, Namibia and Zambia.
              </p>
            )}
          </fieldset>

          {errors.form && (
            <div role="alert" className="mb-5 rounded-xl border border-error-200 bg-error-50 px-4 py-3 text-sm text-error-700">
              {errors.form}
            </div>
          )}

          <form onSubmit={handleSubmit} className="space-y-4" noValidate>
            <div className="grid grid-cols-1 gap-4 sm:grid-cols-2">
              <Input
                label="First name"
                value={form.first_name}
                onChange={(e) => update('first_name', e.target.value)}
                autoComplete="given-name"
                error={errors.first_name}
                icon={<User className="h-5 w-5" />}
                required
              />
              <Input
                label="Last name"
                value={form.last_name}
                onChange={(e) => update('last_name', e.target.value)}
                autoComplete="family-name"
                error={errors.last_name}
                required
              />
            </div>

            <Input
              label="Email"
              type="email"
              value={form.email}
              onChange={(e) => update('email', e.target.value)}
              placeholder="you@example.com"
              autoComplete="email"
              autoCapitalize="none"
              spellCheck={false}
              error={errors.email}
              icon={<Mail className="h-5 w-5" />}
              required
            />

            <PhoneInput
              value={phone}
              onChange={handlePhoneChange}
              error={errors.phone_number}
              helpText="Choose your country code, then type your number."
              required
            />

            <CountrySelect
              label="Country of residence"
              value={form.country_of_residence}
              onChange={(name) => {
                setCountryTouched(true);
                update('country_of_residence', name);
              }}
              error={errors.country_of_residence}
              required
            />

            <div>
              <Input
                label="Password"
                type="password"
                value={form.password}
                onChange={(e) => update('password', e.target.value)}
                placeholder="Create a password"
                autoComplete="new-password"
                error={errors.password}
                icon={<Lock className="h-5 w-5" />}
                required
              />
              <ul className="mt-2 flex flex-wrap gap-x-4 gap-y-1" aria-label="Password requirements">
                {PASSWORD_RULES.map((rule) => {
                  const met = rule.test(form.password);
                  return (
                    <li
                      key={rule.id}
                      className={`flex items-center gap-1 text-xs ${met ? 'text-success-600' : 'text-primary-400'}`}
                    >
                      <Check className={`h-3.5 w-3.5 ${met ? 'opacity-100' : 'opacity-30'}`} aria-hidden />
                      {rule.label}
                      <span className="sr-only">{met ? '(met)' : '(not met)'}</span>
                    </li>
                  );
                })}
              </ul>
            </div>

            <Button type="submit" variant="secondary" size="lg" fullWidth isLoading={isLoading} disabled={isLoading}>
              {isLoading ? 'Creating account…' : role === 'host' ? 'Create host account' : 'Create account'}
            </Button>
          </form>

          <AuthDivider text="or" />
          <SocialAuthButtons mode="signup" redirectUrl={redirectUrl} role={role} />

          <p className="mt-6 text-center text-sm text-primary-500">
            Already have an account?{' '}
            <Link href={loginHref} className="font-semibold text-secondary-600 hover:text-secondary-700">
              Sign in
            </Link>
          </p>
        </div>

        <AuthFooter action="signup" />
      </div>
    </div>
  );
}
