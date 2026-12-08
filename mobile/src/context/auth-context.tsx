import React, { createContext, useContext, useState, useEffect, useCallback, useRef } from 'react';
import AsyncStorage from '@react-native-async-storage/async-storage';
import { useQueryClient } from '@tanstack/react-query';
import { apiClient } from '@/services/api-client';
import { socialAuthService } from '@/services/social-auth';
import { logError, logInfo } from '@/utils/logger';

interface User {
  id: string;
  email: string;
  first_name: string;
  last_name: string;
  phone_number: string;
  country_of_residence: string;
  role: 'guest' | 'host' | 'admin';
  active_profile: 'guest' | 'host';
  is_verified: boolean;
  is_identity_verified?: boolean;
}

interface UpdateProfileData {
  first_name?: string;
  last_name?: string;
  phone_number?: string;
  phone_country?: string;
  country_of_residence?: string;
}

// The last known profile is cached so the app opens signed-in even offline.
const USER_CACHE_KEY = 'auth.cachedUser';

async function readCachedUser(): Promise<User | null> {
  try {
    const raw = await AsyncStorage.getItem(USER_CACHE_KEY);
    return raw ? (JSON.parse(raw) as User) : null;
  } catch {
    return null;
  }
}

function writeCachedUser(user: User | null) {
  const op = user
    ? AsyncStorage.setItem(USER_CACHE_KEY, JSON.stringify(user))
    : AsyncStorage.removeItem(USER_CACHE_KEY);
  op.catch(() => undefined);
}

/** Second sign-in step for 2FA accounts (password or social sign-in). */
interface TwoFactorPending {
  email: string;
  /** Short-lived signed ticket from the server; the password is never kept. */
  challenge: string;
}

/** Thrown by sign-in calls when the account needs its authenticator code. */
export class TwoFactorRequiredError extends Error {
  twoFactorRequired = true;
  constructor() {
    super('2FA_REQUIRED');
    this.name = 'TwoFactorRequiredError';
  }
}

interface AuthContextType {
  user: User | null;
  isAuthenticated: boolean;
  isLoading: boolean;
  twoFactorPending: TwoFactorPending | null;
  login: (email: string, password: string) => Promise<void>;
  loginWith2FA: (token: string) => Promise<void>;
  loginWithBackupCode: (backupCode: string) => Promise<void>;
  loginWithGoogle: () => Promise<void>;
  loginWithFacebook: () => Promise<void>;
  loginWithApple: () => Promise<void>;
  clearTwoFactorPending: () => void;
  register: (userData: any) => Promise<void>;
  logout: () => Promise<void>;
  refreshUser: () => Promise<void>;
  updateProfile: (data: UpdateProfileData) => Promise<void>;
  switchProfile: (mode: 'guest' | 'host') => Promise<void>;
}

const AuthContext = createContext<AuthContextType | undefined>(undefined);

export function AuthProvider({ children }: { children: React.ReactNode }) {
  const [user, setUserState] = useState<User | null>(null);
  const [isLoading, setIsLoading] = useState(true);
  const [isAuthenticated, setIsAuthenticated] = useState(false);
  const [twoFactorPending, setTwoFactorPending] = useState<TwoFactorPending | null>(null);

  const queryClient = useQueryClient();

  const userIdRef = useRef<string | null>(null);

  const setUser = useCallback((next: User | null) => {
    userIdRef.current = next ? String(next.id) : null;
    setUserState(next);
    writeCachedUser(next);
  }, []);

  const signIn = useCallback((profile: User) => {
    // A different account on this device must never see cached data
    // belonging to the previous one.
    if (userIdRef.current && userIdRef.current !== String(profile.id)) queryClient.clear();
    setUser(profile);
    setIsAuthenticated(true);
    setTwoFactorPending(null);
  }, [setUser, queryClient]);

  const signOutLocally = useCallback(() => {
    setUser(null);
    setIsAuthenticated(false);
    setTwoFactorPending(null);
    queryClient.clear();
  }, [setUser, queryClient]);

  // Restore the session on launch, and log out if a refresh is ever rejected.
  useEffect(() => {
    apiClient.setSessionExpiredHandler(signOutLocally);
    bootstrapAsync();
    return () => apiClient.setSessionExpiredHandler(null);
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, []);

  const bootstrapAsync = async () => {
    try {
      const hasSession = await apiClient.hasValidToken();
      if (!hasSession) {
        signOutLocally();
        return;
      }

      // Show the cached profile immediately; revalidate in the background.
      const cached = await readCachedUser();
      if (cached) {
        userIdRef.current = String(cached.id);
        setUserState(cached);
        setIsAuthenticated(true);
        setIsLoading(false);
      }

      try {
        const profile = await apiClient.getUserProfile();
        signIn(profile);
      } catch (profileError: any) {
        const status = profileError?.response?.status;
        if (status === 401 || status === 403) {
          // Refresh was rejected too (interceptor already cleared tokens).
          await apiClient.clearTokens();
          signOutLocally();
        } else if (!cached) {
          // Offline with no cached profile: keep tokens, retry on next launch.
          logInfo('Bootstrap: backend unreachable and no cached profile');
        }
      }
    } catch (error) {
      logError('Bootstrap/session restore error', error);
    } finally {
      setIsLoading(false);
    }
  };

  /** Use the profile from an auth response if present, else fetch it. */
  const finishAuth = async (result: any) => {
    const profile = result?.user && result.user.email ? result.user : await apiClient.getUserProfile();
    signIn(profile);
    return profile;
  };

  /** If the response asks for 2FA, remember the challenge and stop here. */
  const requireSecondFactorIfNeeded = (result: { two_factor_required?: boolean; email?: string; challenge?: string }, email = '') => {
    if (!result?.two_factor_required) return;
    if (!result.challenge) throw new Error('Please sign in again.');
    setTwoFactorPending({ email: result.email || email, challenge: result.challenge });
    throw new TwoFactorRequiredError();
  };

  const login = async (email: string, password: string) => {
    try {
      const result = await apiClient.login(email, password);
      requireSecondFactorIfNeeded(result, email);

      const profile = await finishAuth(result);
      logInfo('User logged in successfully', { userId: profile.id });
    } catch (error) {
      if (!(error instanceof TwoFactorRequiredError)) logError('Login failed', error, { email });
      throw error;
    }
  };

  const loginWith2FA = async (token: string) => {
    if (!twoFactorPending) throw new Error('No pending 2FA session');
    try {
      const result = await apiClient.completeTwoFactorLogin(twoFactorPending.challenge, { token: token.replace(/\D/g, '') });
      const profile = await finishAuth(result);
      logInfo('User logged in with 2FA', { userId: profile.id });
    } catch (error) {
      logError('2FA verification failed', error);
      throw error;
    }
  };

  const loginWithBackupCode = async (backupCode: string) => {
    if (!twoFactorPending) throw new Error('No pending 2FA session');
    try {
      const result = await apiClient.completeTwoFactorLogin(twoFactorPending.challenge, { backup_code: backupCode.trim() });
      const profile = await finishAuth(result);
      logInfo('User logged in with backup code', { userId: profile.id });
    } catch (error) {
      logError('Backup code verification failed', error);
      throw error;
    }
  };

  const clearTwoFactorPending = () => {
    setTwoFactorPending(null);
  };

  const loginWithGoogle = async () => {
    try {
      const result = await socialAuthService.loginWithGoogle();
      requireSecondFactorIfNeeded(result);
      await finishAuth(result);
      logInfo('User logged in with Google', { userId: result.user?.id });
    } catch (error) {
      if (!(error instanceof TwoFactorRequiredError)) logError('Google login failed', error);
      throw error;
    }
  };

  const loginWithFacebook = async () => {
    try {
      const result = await socialAuthService.loginWithFacebook();
      requireSecondFactorIfNeeded(result);
      await finishAuth(result);
      logInfo('User logged in with Facebook', { userId: result.user?.id });
    } catch (error) {
      if (!(error instanceof TwoFactorRequiredError)) logError('Facebook login failed', error);
      throw error;
    }
  };

  const loginWithApple = async () => {
    try {
      const result = await socialAuthService.loginWithApple();
      requireSecondFactorIfNeeded(result);
      await finishAuth(result);
      logInfo('User logged in with Apple', { userId: result.user?.id });
    } catch (error) {
      if (!(error instanceof TwoFactorRequiredError)) logError('Apple login failed', error);
      throw error;
    }
  };

  const register = async (userData: any) => {
    try {
      const result: any = await apiClient.register(userData);
      const profile = await finishAuth(result);
      logInfo('User registered successfully', { userId: profile.id });
    } catch (error) {
      logError('Registration failed', error, { email: userData.email });
      throw error;
    }
  };

  const logout = async () => {
    try {
      // Deactivate push tokens before clearing auth
      try {
        await apiClient.deactivateAllPushTokens();
      } catch {
        // Non-blocking: token deactivation failure shouldn't prevent logout
      }
      logInfo('User logged out successfully');
    } catch (error) {
      logError('Logout error', error);
    } finally {
      // Always end the local session, even if the server call failed.
      await apiClient.clearTokens().catch(() => undefined);
      signOutLocally();
    }
  };

  const refreshUser = async () => {
    try {
      const profile = await apiClient.getUserProfile();
      setUser(profile);
    } catch (error) {
      console.error('Refresh user error:', error);
    }
  };

  const updateProfile = async (data: UpdateProfileData) => {
    try {
      // Drop untouched fields, but allow clearing the phone number.
      const cleanedData = Object.fromEntries(
        Object.entries(data).filter(([key, value]) => value !== undefined && (value !== '' || key === 'phone_number'))
      ) as UpdateProfileData;
      const updatedUser = await apiClient.updateUserProfile(cleanedData);
      setUser(updatedUser);
    } catch (error) {
      console.error('Update profile error:', error);
      throw error;
    }
  };

  const switchProfile = async (mode: 'guest' | 'host') => {
    try {
      const response = await apiClient.post('/users/switch_profile/', { profile: mode });
      const data = response.data;
      if (data.access && data.refresh) {
        await apiClient.saveTokens(data.access, data.refresh);
      }
      // Update user state — ensure active_profile is always set even if backend omits user
      const updatedUser = data.user
        ? { ...data.user, active_profile: data.user.active_profile ?? mode }
        : { ...user!, active_profile: mode };
      setUser(updatedUser);
      logInfo('Profile switched to', { mode });
    } catch (error) {
      console.error('Switch profile error:', error);
      throw error;
    }
  };

  return (
    <AuthContext.Provider
      value={{
        user,
        isAuthenticated,
        isLoading,
        twoFactorPending,
        login,
        loginWith2FA,
        loginWithBackupCode,
        loginWithGoogle,
        loginWithFacebook,
        loginWithApple,
        clearTwoFactorPending,
        register,
        logout,
        refreshUser,
        updateProfile,
        switchProfile,
      }}
    >
      {children}
    </AuthContext.Provider>
  );
}

export function useAuth(): AuthContextType {
  const context = useContext(AuthContext);
  if (context === undefined) {
    throw new Error('useAuth must be used within an AuthProvider');
  }
  return context;
}
