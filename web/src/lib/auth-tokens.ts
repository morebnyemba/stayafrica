/**
 * Single source of truth for JWT storage on the web client.
 *
 * - Access + refresh tokens live in localStorage (read by API helpers).
 * - The access token is mirrored to an `access_token` cookie so Next.js
 *   middleware can gate routes, plus a long-lived `has_session` hint cookie so
 *   middleware does not bounce users whose access token merely expired while
 *   their refresh token is still good.
 * - `refreshAccessToken()` is single-flight: any number of concurrent 401s
 *   share one refresh request, and the rotated refresh token is persisted
 *   (the backend has ROTATE_REFRESH_TOKENS=True).
 */

const ACCESS_KEY = 'access_token';
const REFRESH_KEY = 'refresh_token';

export const API_BASE_URL = (() => {
  const configured = process.env.NEXT_PUBLIC_API_BASE_URL;
  if (configured) return `${configured.replace(/\/api\/v1\/?$/, '').replace(/\/$/, '')}/api/v1`;
  if (typeof window !== 'undefined' && window.location.hostname === 'localhost') {
    return 'http://localhost:8000/api/v1';
  }
  return 'https://api.stayafrica.app/api/v1';
})();

// ── JWT helpers ──────────────────────────────────────────────────────────────

export function decodeJwt(token: string | null | undefined): Record<string, any> | null {
  if (!token) return null;
  try {
    const part = token.split('.')[1];
    const base64 = part.replace(/-/g, '+').replace(/_/g, '/');
    const padded = base64 + '='.repeat((4 - (base64.length % 4)) % 4);
    return JSON.parse(atob(padded));
  } catch {
    return null;
  }
}

/** True if the token exists and has more than `skewSeconds` of life left. */
export function isTokenFresh(token: string | null | undefined, skewSeconds = 30): boolean {
  const payload = decodeJwt(token);
  if (!payload || typeof payload.exp !== 'number') return false;
  return payload.exp * 1000 - Date.now() > skewSeconds * 1000;
}

// ── Storage ──────────────────────────────────────────────────────────────────

const isBrowser = () => typeof window !== 'undefined';

function readCookie(name: string): string | null {
  if (!isBrowser()) return null;
  const match = document.cookie.split('; ').find((c) => c.startsWith(`${name}=`));
  return match ? decodeURIComponent(match.split('=').slice(1).join('=')) : null;
}

export function getAccessToken(): string | null {
  if (!isBrowser()) return null;
  return localStorage.getItem(ACCESS_KEY) || readCookie(ACCESS_KEY);
}

export function getRefreshToken(): string | null {
  if (!isBrowser()) return null;
  return localStorage.getItem(REFRESH_KEY);
}

async function syncCookie(access: string | null, refresh: string | null) {
  if (!isBrowser()) return;
  const refreshExp = decodeJwt(refresh)?.exp;
  const sessionMaxAge =
    typeof refreshExp === 'number' ? Math.max(0, Math.floor(refreshExp - Date.now() / 1000)) : 60 * 60 * 24 * 7;
  try {
    const res = await fetch(access ? '/api/auth/set-cookie' : '/api/auth/clear-cookie', {
      method: 'POST',
      headers: { 'Content-Type': 'application/json' },
      body: access ? JSON.stringify({ token: access, sessionMaxAge }) : undefined,
    });
    if (!res.ok) throw new Error('cookie route failed');
  } catch {
    const secure = window.location.protocol === 'https:' ? '; Secure' : '';
    if (access) {
      document.cookie = `${ACCESS_KEY}=${access}; path=/; max-age=${sessionMaxAge}; SameSite=Lax${secure}`;
      document.cookie = `has_session=1; path=/; max-age=${sessionMaxAge}; SameSite=Lax${secure}`;
    } else {
      document.cookie = `${ACCESS_KEY}=; path=/; max-age=0`;
      document.cookie = `has_session=; path=/; max-age=0`;
    }
  }
}

export async function setTokens(access: string, refresh?: string | null) {
  if (!isBrowser()) return;
  localStorage.setItem(ACCESS_KEY, access);
  if (refresh) localStorage.setItem(REFRESH_KEY, refresh);
  await syncCookie(access, refresh ?? getRefreshToken());
}

export async function clearTokens() {
  if (!isBrowser()) return;
  localStorage.removeItem(ACCESS_KEY);
  localStorage.removeItem(REFRESH_KEY);
  await syncCookie(null, null);
}

// ── Refresh (single flight) ─────────────────────────────────────────────────

let inflight: Promise<string | null> | null = null;

/**
 * Exchange the refresh token for a new access token. Resolves to the new
 * access token, or `null` when the session can't be renewed (caller should
 * treat the user as logged out). Network errors reject so callers can retry
 * instead of logging people out on a flaky connection.
 */
export function refreshAccessToken(): Promise<string | null> {
  if (inflight) return inflight;
  const refresh = getRefreshToken();
  if (!refresh || !isTokenFresh(refresh, 0)) return Promise.resolve(null);

  inflight = (async () => {
    try {
      const res = await fetch(`${API_BASE_URL}/auth/refresh/`, {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ refresh }),
      });
      if (res.status === 400 || res.status === 401) return null;
      if (!res.ok) throw new Error(`Token refresh failed (${res.status})`);
      const data = await res.json();
      if (!data.access) return null;
      await setTokens(data.access, data.refresh || refresh);
      return data.access as string;
    } finally {
      inflight = null;
    }
  })();
  return inflight;
}

/** Returns a usable access token, refreshing it first if it is about to expire. */
export async function getValidAccessToken(): Promise<string | null> {
  const access = getAccessToken();
  if (isTokenFresh(access)) return access;
  try {
    return await refreshAccessToken();
  } catch {
    // Offline / server hiccup: let the request try with what we have.
    return access;
  }
}

// ── Error extraction ────────────────────────────────────────────────────────

/**
 * Turn any backend error payload into `{ message, fieldErrors }`.
 * Handles DRF field errors, `{detail}`, `{error}` and the wrapped
 * `{success:false, error:{detail}}` shape from the custom exception handler.
 */
export function extractApiError(
  data: unknown,
  fallback = 'Something went wrong. Please try again.',
): { message: string; fieldErrors: Record<string, string> } {
  const fieldErrors: Record<string, string> = {};
  const messages: string[] = [];

  const walk = (value: unknown, field?: string) => {
    if (value == null) return;
    if (typeof value === 'string') {
      if (field) fieldErrors[field] ??= value;
      messages.push(value);
      return;
    }
    if (Array.isArray(value)) {
      value.forEach((v) => walk(v, field));
      return;
    }
    if (typeof value === 'object') {
      const obj = value as Record<string, unknown>;
      if ('success' in obj && 'error' in obj) return walk(obj.error, field);
      for (const [key, v] of Object.entries(obj)) {
        if (key === 'status_code' || key === 'code' || key === 'success') continue;
        if (key === 'detail' || key === 'error' || key === 'message' || key === 'non_field_errors') walk(v, field);
        else walk(v, key);
      }
    }
  };

  walk(data);
  return { message: messages[0] || fallback, fieldErrors };
}
