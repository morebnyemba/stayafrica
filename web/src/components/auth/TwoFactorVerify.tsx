'use client';

import { useState } from 'react';
import { ShieldCheck } from 'lucide-react';
import { AuthError, useAuthStore } from '@/store/auth-store';
import type { User } from '@/types';

interface TwoFactorVerifyProps {
  onSuccess: (user: User | null) => void;
  /** Leave the 2FA step. `message` explains why when the step timed out. */
  onBack: (message?: string) => void;
}

/**
 * Second sign-in step for accounts with 2FA, after either password or
 * Google/Facebook/Apple sign-in. Uses the pending challenge in the auth store.
 */
export default function TwoFactorVerify({ onSuccess, onBack }: TwoFactorVerifyProps) {
  const loginWith2FA = useAuthStore((s) => s.loginWith2FA);
  const loginWithBackupCode = useAuthStore((s) => s.loginWithBackupCode);
  const [code, setCode] = useState('');
  const [useBackupCode, setUseBackupCode] = useState(false);
  const [backupCode, setBackupCode] = useState('');
  const [isLoading, setIsLoading] = useState(false);
  const [error, setError] = useState('');

  const submit = async (value: string, backup: boolean) => {
    setIsLoading(true);
    setError('');
    try {
      const user = backup ? await loginWithBackupCode(value.trim()) : await loginWith2FA(value);
      onSuccess(user);
    } catch (err) {
      if (err instanceof AuthError && err.challengeExpired) {
        onBack('That took a little too long. Please sign in again.');
        return;
      }
      setError(err instanceof Error ? err.message : 'Verification failed. Please try again.');
      if (!backup) setCode('');
    } finally {
      setIsLoading(false);
    }
  };

  const handleVerify = (e: React.FormEvent) => {
    e.preventDefault();
    void submit(useBackupCode ? backupCode : code, useBackupCode);
  };

  return (
    <div className="space-y-6 rounded-2xl border border-primary-100 bg-white p-6 shadow-elevated sm:p-8">
      <div className="text-center">
        <div className="mx-auto mb-3 flex h-12 w-12 items-center justify-center rounded-full bg-secondary-50">
          <ShieldCheck className="h-6 w-6 text-secondary-600" />
        </div>
        <h2 className="text-2xl font-bold text-primary-900">Two-step verification</h2>
        <p className="mt-2 text-sm text-primary-500">
          {useBackupCode
            ? 'Enter one of the backup codes you saved when you turned on 2FA.'
            : 'Enter the 6-digit code from your authenticator app.'}
        </p>
      </div>

      <form onSubmit={handleVerify} className="space-y-4" noValidate>
        {useBackupCode ? (
          <div>
            <label htmlFor="backup-code" className="mb-2 block text-sm font-medium text-primary-700">
              Backup code
            </label>
            <input
              id="backup-code"
              type="text"
              autoComplete="off"
              autoCapitalize="none"
              spellCheck={false}
              value={backupCode}
              onChange={(e) => setBackupCode(e.target.value)}
              placeholder="xxxxxxxx-xxxxxxxx"
              aria-invalid={!!error}
              className="h-11 w-full rounded-lg border-2 border-neutral-300 px-3 font-mono focus:border-primary-500 focus:outline-none focus:ring-2 focus:ring-primary-500"
              autoFocus
            />
          </div>
        ) : (
          <div>
            <label htmlFor="code" className="mb-2 block text-sm font-medium text-primary-700">
              Verification code
            </label>
            <input
              id="code"
              type="text"
              inputMode="numeric"
              autoComplete="one-time-code"
              pattern="[0-9]*"
              maxLength={6}
              value={code}
              onChange={(e) => {
                const digits = e.target.value.replace(/\D/g, '').slice(0, 6);
                setCode(digits);
                // Submit automatically once all six digits are in.
                if (digits.length === 6 && !isLoading) void submit(digits, false);
              }}
              placeholder="000000"
              aria-invalid={!!error}
              className="h-14 w-full rounded-lg border-2 border-neutral-300 px-3 text-center text-2xl tracking-[0.5em] focus:border-primary-500 focus:outline-none focus:ring-2 focus:ring-primary-500"
              autoFocus
            />
          </div>
        )}

        {error && (
          <p role="alert" className="text-sm text-error-600">
            {error}
          </p>
        )}

        <button
          type="submit"
          disabled={isLoading || (useBackupCode ? !backupCode.trim() : code.length !== 6)}
          className="h-11 w-full rounded-lg bg-secondary-600 px-3 text-sm font-semibold text-white shadow-sm transition hover:bg-secondary-700 disabled:cursor-not-allowed disabled:opacity-50"
        >
          {isLoading ? 'Verifying…' : 'Verify and sign in'}
        </button>

        <div className="flex items-center justify-between text-sm">
          <button
            type="button"
            onClick={() => {
              setUseBackupCode(!useBackupCode);
              setError('');
            }}
            className="font-medium text-secondary-700 hover:text-secondary-800"
          >
            {useBackupCode ? 'Use authenticator app' : 'Use a backup code'}
          </button>
          <button type="button" onClick={() => onBack()} className="text-primary-500 hover:text-primary-700">
            ← Back
          </button>
        </div>
      </form>
    </div>
  );
}
