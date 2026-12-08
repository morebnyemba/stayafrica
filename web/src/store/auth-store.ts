import { create } from 'zustand';
import { persist } from 'zustand/middleware';
import { User } from '@/types';
import { queryClient } from '@/services/query-client';
import {
  API_BASE_URL as API_BASE,
  clearTokens,
  decodeJwt,
  extractApiError,
  getAccessToken,
  getRefreshToken,
  getValidAccessToken,
  isTokenFresh,
  refreshAccessToken,
  setTokens,
} from '@/lib/auth-tokens';

// ── Proactive refresh timer ─────────────────────────────────────────────────
// Instead of logging people out when the access token expires, renew it a
// minute before expiry. Users are only signed out when the refresh token
// itself is no longer valid.
let refreshTimer: ReturnType<typeof setTimeout> | null = null;

function clearRefreshTimer() {
  if (refreshTimer) {
    clearTimeout(refreshTimer);
    refreshTimer = null;
  }
}

function scheduleRefresh(access: string | null) {
  clearRefreshTimer();
  if (typeof window === 'undefined' || !access) return;
  const exp = decodeJwt(access)?.exp;
  if (typeof exp !== 'number') return;
  const delay = Math.max(5_000, exp * 1000 - Date.now() - 60_000);
  // setTimeout overflows above ~24.8 days; cap and re-check.
  refreshTimer = setTimeout(async () => {
    try {
      const next = await refreshAccessToken();
      if (next) {
        scheduleRefresh(next);
      } else {
        useAuthStore.getState().logout();
        window.location.replace('/login?expired=1');
      }
    } catch {
      // Network blip: try again shortly.
      scheduleRefresh(getAccessToken());
    }
  }, Math.min(delay, 2_000_000_000));
}

export class AuthError extends Error {
  fieldErrors: Record<string, string>;
  status?: number;
  twoFactorRequired?: boolean;
  /** The 2FA sign-in step timed out; the user must sign in again. */
  challengeExpired?: boolean;
  constructor(message: string, fieldErrors: Record<string, string> = {}, status?: number) {
    super(message);
    this.fieldErrors = fieldErrors;
    this.status = status;
  }
}

async function readJson(response: Response): Promise<any> {
  try {
    return await response.json();
  } catch {
    return {};
  }
}

async function toAuthError(response: Response, fallback: string): Promise<AuthError> {
  if (response.status === 429) {
    return new AuthError('Too many attempts. Please wait a minute and try again.', {}, 429);
  }
  if (response.status >= 500) {
    return new AuthError('Our servers are having trouble right now. Please try again shortly.', {}, response.status);
  }
  const { message, fieldErrors } = extractApiError(await readJson(response), fallback);
  return new AuthError(message, fieldErrors, response.status);
}

async function postJson(path: string, body: unknown, token?: string | null) {
  try {
    return await fetch(`${API_BASE}${path}`, {
      method: 'POST',
      headers: {
        'Content-Type': 'application/json',
        ...(token ? { Authorization: `Bearer ${token}` } : {}),
      },
      body: JSON.stringify(body ?? {}),
    });
  } catch {
    throw new AuthError('Can’t reach StayAfrica. Check your internet connection and try again.');
  }
}

/** Second sign-in step for 2FA accounts (password or social sign-in). */
export interface TwoFactorPending {
  email: string;
  /** Short-lived signed ticket from the server; we never keep the password. */
  challenge: string;
}

export interface RegisterPayload {
  email: string;
  password: string;
  first_name: string;
  last_name: string;
  phone_number: string;
  phone_country?: string;
  country_of_residence: string;
  role: 'guest' | 'host';
}

interface AuthState {
  user: User | null;
  isLoading: boolean;
  isAuthenticated: boolean;
  twoFactorPending: TwoFactorPending | null;
  setUser: (user: User | null) => void;
  setLoading: (loading: boolean) => void;
  /** Store tokens + user from any successful auth response (login, 2FA, social). */
  completeLogin: (data: { access: string; refresh: string; user?: User }) => Promise<User | null>;
  login: (email: string, password: string) => Promise<User>;
  /** Begin the 2FA step from a `{two_factor_required, email, challenge}` response. */
  startTwoFactor: (data: { email?: string; challenge?: string }) => void;
  loginWith2FA: (code: string) => Promise<User | null>;
  loginWithBackupCode: (backupCode: string) => Promise<User | null>;
  clearTwoFactorPending: () => void;
  register: (userData: RegisterPayload) => Promise<User | null>;
  logout: () => void;
  updateProfile: (userData: Partial<User> & { phone_country?: string }) => Promise<void>;
  upgradeToHost: () => Promise<User>;
  switchProfile: (mode: 'guest' | 'host') => Promise<void>;
  fetchUserProfile: (token?: string | null) => Promise<void>;
  initializeAuth: () => Promise<void>;
}

let initPromise: Promise<void> | null = null;

async function finishTwoFactor(
  proof: { token?: string; backup_code?: string },
  fallback: string,
): Promise<User | null> {
  const { twoFactorPending, completeLogin } = useAuthStore.getState();
  if (!twoFactorPending) throw new AuthError('Your sign-in session has expired. Please sign in again.');
  const response = await postJson('/auth/login/2fa/', { challenge: twoFactorPending.challenge, ...proof });
  if (!response.ok) {
    const data = response.status === 401 ? await readJson(response.clone()) : {};
    const err = await toAuthError(response, fallback);
    // The challenge lasts 5 minutes; after that the user must sign in again.
    err.challengeExpired = !!(data?.challenge_expired || data?.error?.detail?.challenge_expired);
    throw err;
  }
  return completeLogin(await readJson(response));
}

export const useAuthStore = create<AuthState>()(
  persist(
    (set, get) => ({
      user: null,
      isLoading: true,
      isAuthenticated: false,
      twoFactorPending: null,

      setUser: (user) => set({ user, isAuthenticated: !!user }),
      setLoading: (isLoading) => set({ isLoading }),
      clearTwoFactorPending: () => set({ twoFactorPending: null }),

      completeLogin: async ({ access, refresh, user }) => {
        await setTokens(access, refresh);
        scheduleRefresh(access);
        if (user) {
          set({ user, isAuthenticated: true, isLoading: false, twoFactorPending: null });
          return user;
        }
        set({ twoFactorPending: null });
        await get().fetchUserProfile(access);
        return get().user;
      },

      fetchUserProfile: async (tokenArg) => {
        const token = tokenArg || (await getValidAccessToken());
        if (!token) {
          set({ user: null, isAuthenticated: false, isLoading: false });
          return;
        }
        try {
          let response = await fetch(`${API_BASE}/users/profile/`, {
            headers: { Authorization: `Bearer ${token}` },
          });
          if (response.status === 401) {
            const renewed = await refreshAccessToken().catch(() => null);
            if (renewed) {
              response = await fetch(`${API_BASE}/users/profile/`, {
                headers: { Authorization: `Bearer ${renewed}` },
              });
            }
          }
          if (response.ok) {
            set({ user: await response.json(), isAuthenticated: true, isLoading: false });
            scheduleRefresh(getAccessToken());
          } else if (response.status === 401 || response.status === 403) {
            await clearTokens();
            set({ user: null, isAuthenticated: false, isLoading: false });
          } else {
            // Server error: keep the cached user rather than logging out.
            set({ isAuthenticated: !!get().user, isLoading: false });
          }
        } catch {
          // Offline: keep the cached session; requests will retry later.
          set({ isAuthenticated: !!get().user, isLoading: false });
        }
      },

      initializeAuth: async () => {
        if (typeof window === 'undefined') return;
        if (initPromise) return initPromise;
        initPromise = (async () => {
          const access = getAccessToken();
          const refresh = getRefreshToken();
          if (!access && !refresh) {
            set({ user: null, isAuthenticated: false, isLoading: false });
            return;
          }
          if (isTokenFresh(access) && get().user) {
            // Cached user + good token: render immediately, revalidate quietly.
            set({ isAuthenticated: true, isLoading: false });
            scheduleRefresh(access);
            void get().fetchUserProfile(access);
            return;
          }
          await get().fetchUserProfile();
        })().finally(() => {
          initPromise = null;
        });
        return initPromise;
      },

      login: async (email, password) => {
        const response = await postJson('/auth/login/', { email: email.trim(), password });
        if (!response.ok) throw await toAuthError(response, 'Incorrect email or password.');

        const data = await readJson(response);
        if (data.two_factor_required) {
          get().startTwoFactor({ email: data.email || email.trim(), challenge: data.challenge });
          const err = new AuthError('2FA_REQUIRED');
          err.twoFactorRequired = true;
          throw err;
        }
        const user = await get().completeLogin(data);
        if (!user) throw new AuthError('Signed in, but we could not load your profile. Please refresh.');
        return user;
      },

      startTwoFactor: ({ email, challenge }) => {
        if (!challenge) throw new AuthError('Please sign in again.');
        set({ twoFactorPending: { email: email || '', challenge } });
      },

      loginWith2FA: async (code) => finishTwoFactor({ token: code }, 'That code didn’t work. Please try again.'),

      loginWithBackupCode: async (backupCode) =>
        finishTwoFactor({ backup_code: backupCode }, 'That backup code didn’t work.'),

      register: async (userData) => {
        const response = await postJson('/users/register/', userData);
        if (!response.ok) throw await toAuthError(response, 'We couldn’t create your account. Please check the form.');
        const data = await readJson(response);
        const { access, refresh, user, ...flatUser } = data;
        return get().completeLogin({ access, refresh, user: (user ?? flatUser) as User });
      },

      logout: () => {
        if (typeof window === 'undefined') return;
        clearRefreshTimer();
        void clearTokens();
        // Don't leave the previous user's bookings/messages in the cache.
        queryClient.clear();
        set({ user: null, isAuthenticated: false, isLoading: false, twoFactorPending: null });
      },

      updateProfile: async (userData) => {
        const token = await getValidAccessToken();
        const response = await fetch(`${API_BASE}/users/profile/`, {
          method: 'PATCH',
          headers: { Authorization: `Bearer ${token}`, 'Content-Type': 'application/json' },
          body: JSON.stringify(userData),
        });
        if (!response.ok) throw await toAuthError(response, 'Profile update failed');
        set({ user: await response.json() });
      },

      upgradeToHost: async () => {
        const token = await getValidAccessToken();
        if (!token) throw new AuthError('Please sign in again.');
        const response = await postJson('/users/upgrade_to_host/', {}, token);
        if (!response.ok) throw await toAuthError(response, 'Upgrade failed');
        const data = await readJson(response);
        if (data.access) {
          await setTokens(data.access, data.refresh);
          scheduleRefresh(data.access);
        }
        const updatedUser = data.user || data;
        set({ user: updatedUser, isAuthenticated: true });
        return updatedUser;
      },

      switchProfile: async (mode) => {
        const token = await getValidAccessToken();
        if (!token) throw new AuthError('Please sign in again.');
        const response = await postJson('/users/switch_profile/', { profile: mode }, token);
        if (!response.ok) throw await toAuthError(response, 'Failed to switch profile');
        const data = await readJson(response);
        if (data.access) {
          await setTokens(data.access, data.refresh);
          scheduleRefresh(data.access);
        }
        set({ user: data.user || get().user, isAuthenticated: true });
      },
    }),
    {
      name: 'auth-storage',
      partialize: (state) => ({ user: state.user }), // Only persist user data
    },
  ),
);

/**
 * Hook for components. Kicks off (deduplicated) session restoration on first
 * use; `isLoading` stays true until we know whether the user is signed in.
 */
export const useAuth = () => {
  const store = useAuthStore();
  if (typeof window !== 'undefined' && store.isLoading) {
    void store.initializeAuth();
  }
  return store;
};
