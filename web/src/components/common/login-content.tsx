'use client';

import { useEffect, useState } from 'react';
import { useAuth } from '@/store/auth-store';
import { useSearchParams } from 'next/navigation';
import Link from 'next/link';
import { Mail, Lock, Building2, Plane } from 'lucide-react';
import { Input, Button } from '@/components/ui';
import { toast } from 'react-hot-toast';
import { validateEmail } from '@/lib/validation';
import type { User } from '@/types';
import SocialAuthButtons from '@/components/auth/SocialAuthButtons';
import TwoFactorVerify from '@/components/auth/TwoFactorVerify';
import { AuthDivider } from '@/components/auth/AuthDivider';
import { AuthFooter } from '@/components/auth/AuthFooter';

export type LoginMode = 'universal' | 'guest' | 'host';

interface LoginContentProps {
  loginMode?: LoginMode;
}

const LOGIN_CONFIG: Record<LoginMode, {
  heading: string;
  subtitle: string;
  defaultRedirect: string;
  icon?: React.ReactNode;
  registerHint: string;
  registerLabel: string;
}> = {
  universal: {
    heading: 'Sign In',
    subtitle: 'Welcome back to StayAfrica',
    defaultRedirect: '/dashboard',
    registerHint: 'New to StayAfrica?',
    registerLabel: 'Create an Account',
  },
  guest: {
    heading: 'Traveler Login',
    subtitle: 'Welcome back, Traveler! Find your next stay.',
    defaultRedirect: '/explore',
    icon: <Plane className="w-6 h-6 text-sky-400" />,
    registerHint: 'New to StayAfrica?',
    registerLabel: 'Create a Traveler Account',
  },
  host: {
    heading: 'Host Portal',
    subtitle: 'Welcome back, Host! Manage your properties.',
    defaultRedirect: '/host/dashboard',
    icon: <Building2 className="w-6 h-6 text-secondary-400" />,
    registerHint: 'Want to list your property?',
    registerLabel: 'Become a Host',
  },
};

function getRedirectUrl(searchParams: URLSearchParams, defaultRedirect: string): string {
  const redirect = searchParams.get('redirect');
  // Only allow same-site relative paths ("//evil.com" is protocol-relative!)
  if (redirect && redirect.startsWith('/') && !redirect.startsWith('//') && !redirect.startsWith('/\\')) {
    return redirect;
  }
  return defaultRedirect;
}

export function LoginContent({ loginMode = 'universal' }: LoginContentProps) {
  const { login, logout, twoFactorPending, clearTwoFactorPending } = useAuth();
  const searchParams = useSearchParams();
  const config = LOGIN_CONFIG[loginMode];
  const redirectUrl = getRedirectUrl(searchParams, config.defaultRedirect);
  const [isLoading, setIsLoading] = useState(false);
  const [showTwoFactor, setShowTwoFactor] = useState(false);
  const [formData, setFormData] = useState({
    email: '',
    password: '',
  });
  const [errors, setErrors] = useState<{ email?: string; password?: string; form?: string }>({});

  // Explain why the user landed here.
  useEffect(() => {
    if (searchParams.get('expired')) {
      setErrors({ form: 'Your session ended. Please sign in again.' });
    } else if (searchParams.get('error') === 'admin_access_required') {
      setErrors({ form: 'Please sign in with an admin account to continue.' });
    }
  }, [searchParams]);

  const validateForm = () => {
    const newErrors: { email?: string; password?: string } = {};

    if (!formData.email.trim()) {
      newErrors.email = 'Email address is required';
    } else if (!validateEmail(formData.email.trim()).isValid) {
      newErrors.email = 'Please enter a valid email address';
    }

    // Never apply sign-up password rules at sign-in: older accounts may have
    // passwords that pre-date them and must still be able to log in.
    if (!formData.password) {
      newErrors.password = 'Password is required';
    }

    setErrors(newErrors);
    return Object.keys(newErrors).length === 0;
  };

  const finishLogin = (user: User | null) => {
    // Host portal: only hosts/admins may continue.
    if (loginMode === 'host' && user && user.role !== 'host' && user.role !== 'admin') {
      logout();
      clearTwoFactorPending();
      setShowTwoFactor(false);
      setErrors({ form: 'This portal is for hosts. Sign in as a traveler, or become a host from your dashboard.' });
      return;
    }
    toast.success(`Welcome back${user?.first_name ? `, ${user.first_name}` : ''}!`);
    // Full navigation so middleware/SSR see the new cookie
    window.location.replace(redirectUrl);
  };

  const handleSubmit = async (e: React.FormEvent) => {
    e.preventDefault();
    if (isLoading || !validateForm()) return;

    setIsLoading(true);
    try {
      const user = await login(formData.email, formData.password);
      finishLogin(user);
    } catch (error: any) {
      if (error?.twoFactorRequired) {
        setShowTwoFactor(true);
      } else {
        setErrors({ form: error?.message || 'Incorrect email or password.' });
        setFormData((prev) => ({ ...prev, password: '' }));
      }
    } finally {
      setIsLoading(false);
    }
  };

  // Determine the register URL based on login mode
  const registerUrl = loginMode === 'host'
    ? '/register?role=host'
    : '/register';

  // Show 2FA verification screen when required
  if (showTwoFactor && twoFactorPending) {
    return (
      <div className="min-h-screen flex items-center justify-center py-8 px-4 sm:py-12 bg-gradient-to-br from-sand-100 via-secondary-50 to-primary-50">
        <div className="w-full max-w-md">
          <div className="text-center mb-8">
            <Link href="/" className="inline-flex items-center justify-center">
              <img src="/logo.png" alt="StayAfrica" className="h-28 w-auto" />
            </Link>
          </div>
          <TwoFactorVerify
            email={twoFactorPending.email}
            password={twoFactorPending.password}
            onSuccess={finishLogin}
            onBack={() => {
              setShowTwoFactor(false);
              clearTwoFactorPending();
            }}
          />
        </div>
      </div>
    );
  }

  return (
    <div className="min-h-screen flex items-center justify-center py-8 px-4 sm:py-12 bg-gradient-to-br from-sand-100 via-secondary-50 to-primary-50">
      <div className="w-full max-w-md">
        {/* Logo/Branding */}
        <div className="text-center mb-6 sm:mb-8">
          <Link href="/" className="inline-flex items-center justify-center">
            <img src="/logo.png" alt="StayAfrica" className="h-20 sm:h-28 w-auto" />
          </Link>
          <p className="text-primary-600 mt-2 text-sm sm:text-base">
            {config.subtitle}
          </p>
        </div>

        <div className="bg-white rounded-2xl shadow-elevated p-6 sm:p-8 border border-primary-100">
          <div className="flex items-center justify-center gap-2 mb-6">
            {config.icon}
            <h1 className="text-2xl sm:text-3xl font-bold text-center text-primary-900">
              {config.heading}
            </h1>
          </div>

          {/* Host login notice */}
          {loginMode === 'host' && (
            <div className="mb-5 px-4 py-3 rounded-xl bg-secondary-50 border border-secondary-200">
              <p className="text-xs text-secondary-700 text-center">
                This portal is exclusively for registered hosts. Not a host?{' '}
                <Link href="/login/guest" className="font-semibold underline hover:text-secondary-900">
                  Log in as a traveler
                </Link>
              </p>
            </div>
          )}

          {errors.form && (
            <div role="alert" className="mb-5 rounded-xl border border-error-200 bg-error-50 px-4 py-3 text-sm text-error-700">
              {errors.form}
            </div>
          )}

          <form onSubmit={handleSubmit} className="space-y-5" noValidate>
            {/* Email Field */}
            <Input
              label="Email Address"
              type="email"
              value={formData.email}
              onChange={(e) => setFormData({ ...formData, email: e.target.value })}
              placeholder="you@example.com"
              autoComplete="email"
              autoCapitalize="none"
              spellCheck={false}
              autoFocus
              disabled={isLoading}
              error={errors.email}
              icon={<Mail className="w-5 h-5" />}
              required
            />

            {/* Password Field */}
            <Input
              label="Password"
              type="password"
              value={formData.password}
              onChange={(e) => setFormData({ ...formData, password: e.target.value })}
              placeholder="Your password"
              autoComplete="current-password"
              disabled={isLoading}
              error={errors.password}
              icon={<Lock className="w-5 h-5" />}
              required
            />

            {/* Sessions persist (with silent token refresh) until sign-out. */}
            <div className="flex items-center justify-end -mt-2">
              <Link
                href="/forgot-password"
                className="text-sm text-secondary-600 hover:text-secondary-700 font-medium"
              >
                Forgot password?
              </Link>
            </div>

            {/* Submit Button */}
            <Button
              type="submit"
              variant="secondary"
              fullWidth
              size="lg"
              isLoading={isLoading}
              disabled={isLoading}
            >
              {isLoading ? 'Signing In...' : config.heading === 'Sign In' ? 'Sign In' : `Sign In as ${loginMode === 'host' ? 'Host' : 'Traveler'}`}
            </Button>
          </form>

          <AuthDivider text="or" />

          {/* Social Auth */}
          <SocialAuthButtons mode="signin" redirectUrl={redirectUrl} />

          {/* Sign Up Link */}
          <div className="mt-6 text-center">
            <p className="text-sm text-primary-600 mb-3">{config.registerHint}</p>
            <Link
              href={redirectUrl !== config.defaultRedirect ? `${registerUrl}${registerUrl.includes('?') ? '&' : '?'}redirect=${encodeURIComponent(redirectUrl)}` : registerUrl}
              className="inline-flex w-full items-center justify-center rounded-lg border-2 border-secondary-500 px-6 py-2.5 text-base font-semibold text-secondary-700 hover:bg-secondary-50 transition-colors focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-offset-2 focus-visible:ring-secondary-500"
            >
              {config.registerLabel}
            </Link>
          </div>

          {/* Link to other login modes */}
          {loginMode !== 'universal' && (
            <div className="mt-4 text-center">
              <Link
                href="/login"
                className="text-xs text-primary-400 hover:text-primary-600 transition"
              >
                Use universal login instead
              </Link>
            </div>
          )}
        </div>

        <AuthFooter action="signin" />
      </div>
    </div>
  );
}
