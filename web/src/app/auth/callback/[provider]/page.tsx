'use client';

import { useEffect, useRef, useState } from 'react';
import { useParams, useSearchParams } from 'next/navigation';
import { useAuthStore } from '@/store/auth-store';
import { API_BASE_URL as API_BASE, extractApiError } from '@/lib/auth-tokens';
import { Loader2, AlertCircle, CheckCircle2 } from 'lucide-react';
import Link from 'next/link';
import TwoFactorVerify from '@/components/auth/TwoFactorVerify';

/** Go where the user was heading before sign-in, or the dashboard. */
function redirectAfterLogin() {
  const savedRedirect = localStorage.getItem('auth_redirect');
  const destination =
    savedRedirect && savedRedirect.startsWith('/') && !savedRedirect.startsWith('//')
      ? savedRedirect
      : '/dashboard';
  localStorage.removeItem('auth_redirect');
  window.location.replace(destination);
}


export default function OAuthCallbackPage() {
  const params = useParams();
  const searchParams = useSearchParams();
  const completeLogin = useAuthStore((s) => s.completeLogin);
  const startTwoFactor = useAuthStore((s) => s.startTwoFactor);
  const clearTwoFactorPending = useAuthStore((s) => s.clearTwoFactorPending);
  // The auth code is single-use: never exchange it twice (React strict mode
  // runs effects twice in development).
  const handled = useRef(false);
  const [status, setStatus] = useState<'loading' | 'two-factor' | 'success' | 'error'>('loading');
  const [errorMessage, setErrorMessage] = useState('');

  const provider = params.provider as string;

  useEffect(() => {
    if (handled.current) return;
    handled.current = true;
    const handleCallback = async () => {
      const code = searchParams.get('code');
      const state = searchParams.get('state');
      const error = searchParams.get('error');

      if (error) {
        setStatus('error');
        setErrorMessage(
          searchParams.get('error_description') || 
          `Authentication with ${provider} was cancelled or failed.`
        );
        return;
      }

      if (!code) {
        setStatus('error');
        setErrorMessage('No authorization code received. Please try again.');
        return;
      }

      // Validate CSRF state parameter
      const savedState = sessionStorage.getItem('oauth_state');
      sessionStorage.removeItem('oauth_state');
      if (!savedState || state !== savedState) {
        setStatus('error');
        setErrorMessage('Security validation failed (state mismatch). Please try again.');
        return;
      }

      try {
        // Read role selected before OAuth redirect (signup flow)
        const oauthRole = sessionStorage.getItem('oauth_role');
        sessionStorage.removeItem('oauth_role');

        // Exchange authorization code for tokens via backend
        const response = await fetch(`${API_BASE}/auth/social/${provider}/login/`, {
          method: 'POST',
          headers: { 'Content-Type': 'application/json' },
          body: JSON.stringify({
            code,
            ...(state && { state }),
            ...(oauthRole && { role: oauthRole }),
            redirect_uri: `${window.location.origin}/auth/callback/${provider}`,
          }),
        });

        if (response.ok) {
          const data = await response.json();
          if (data.two_factor_required) {
            // Account has 2FA: the provider sign-in is only the first step.
            startTwoFactor(data);
            setStatus('two-factor');
            return;
          }
          await completeLogin(data);
          setStatus('success');
          redirectAfterLogin();
        } else {
          const errorData = await response.json().catch(() => ({}));
          setStatus('error');
          setErrorMessage(
            extractApiError(errorData, `Failed to authenticate with ${provider}. Please try again.`).message
          );
        }
      } catch (err) {
        console.error('OAuth callback error:', err);
        setStatus('error');
        setErrorMessage('An unexpected error occurred. Please try again.');
      }
    };

    handleCallback();
  }, [provider, searchParams, completeLogin, startTwoFactor]);

  const providerName = provider.charAt(0).toUpperCase() + provider.slice(1);

  return (
    <div className="min-h-screen flex items-center justify-center py-12 px-4 bg-gradient-to-br from-sand-100 via-secondary-50 to-primary-50">
      <div className="w-full max-w-md">
        <div className="text-center mb-8">
          <Link href="/" className="inline-flex items-center justify-center">
            <img src="/logo.png" alt="StayAfrica" className="h-20 w-auto" />
          </Link>
        </div>

        {status === 'two-factor' ? (
          <TwoFactorVerify
            onSuccess={() => {
              setStatus('success');
              redirectAfterLogin();
            }}
            onBack={(message) => {
              clearTwoFactorPending();
              setErrorMessage(message || 'Sign-in cancelled.');
              setStatus('error');
            }}
          />
        ) : (
        <div className="bg-white rounded-2xl shadow-elevated p-8 border border-primary-100 text-center">
          {status === 'loading' && (
            <>
              <Loader2 className="w-12 h-12 text-secondary-500 mx-auto mb-4 animate-spin" />
              <h2 className="text-xl font-bold text-primary-900 mb-2">
                Signing in with {providerName}
              </h2>
              <p className="text-primary-600">
                Please wait while we complete your authentication...
              </p>
            </>
          )}

          {status === 'success' && (
            <>
              <CheckCircle2 className="w-12 h-12 text-green-500 mx-auto mb-4" />
              <h2 className="text-xl font-bold text-primary-900 mb-2">
                Successfully signed in!
              </h2>
              <p className="text-primary-600">
                Redirecting to your dashboard...
              </p>
            </>
          )}

          {status === 'error' && (
            <>
              <AlertCircle className="w-12 h-12 text-red-500 mx-auto mb-4" />
              <h2 className="text-xl font-bold text-primary-900 mb-2">
                Authentication Failed
              </h2>
              <p className="text-primary-600 mb-6">
                {errorMessage}
              </p>
              <div className="space-y-3">
                <Link
                  href="/login"
                  className="inline-flex w-full items-center justify-center rounded-lg bg-secondary-500 px-6 py-3 text-base font-medium text-neutral-900 hover:bg-secondary-600"
                >
                  Back to Sign In
                </Link>
                <Link
                  href="/register"
                  className="inline-flex w-full items-center justify-center rounded-lg border border-primary-300 px-6 py-3 text-base font-medium text-primary-700 hover:bg-sand-50"
                >
                  Create Account
                </Link>
              </div>
            </>
          )}
        </div>
        )}
      </div>
    </div>
  );
}
