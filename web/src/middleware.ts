import { NextResponse } from 'next/server';
import type { NextRequest } from 'next/server';

// Define which routes require authentication
const protectedRoutes = [
  '/dashboard',
  '/booking',
  '/bookings',
  '/profile',
  '/messages',
  '/host',
  '/wishlist',
];

// Define admin routes (require admin role)
const adminRoutes = ['/admin'];

// Define auth routes (redirect to dashboard if already logged in)
const authRoutes = ['/login', '/register'];

// Helper function to decode JWT and check if it's still valid (not expired)
function decodePayload(token: string): Record<string, any> {
  const base64 = token.split('.')[1].replace(/-/g, '+').replace(/_/g, '/');
  return JSON.parse(atob(base64 + '='.repeat((4 - (base64.length % 4)) % 4)));
}

function isTokenValid(token: string): boolean {
  try {
    const payload = decodePayload(token);
    // Check expiration — JWT exp is in seconds, Date.now() in milliseconds
    if (payload.exp && Date.now() >= payload.exp * 1000) {
      return false;
    }
    return true;
  } catch {
    return false;
  }
}

// Helper function to decode JWT and check if user is admin
function isUserAdmin(token: string): boolean {
  try {
    // Decode JWT (without verification - just to read the payload)
    const payload = decodePayload(token);
    // User is admin if role is 'admin' OR is_staff is true (matches backend logic)
    return payload.role === 'admin' || payload.is_staff === true;
  } catch (error) {
    return false;
  }
}

function getTokenPayload(token: string): Record<string, any> | null {
  try {
    return decodePayload(token);
  } catch {
    return null;
  }
}

function isUserVerified(token: string): boolean {
  const payload = getTokenPayload(token);
  return payload?.is_verified === true;
}

function getUserEmail(token: string): string | null {
  const payload = getTokenPayload(token);
  return typeof payload?.email === 'string' ? payload.email : null;
}

// Helper: delete expired cookie on any response (including redirects)
function withExpiredCookieCleanup(
  request: NextRequest,
  res: NextResponse,
  token: string | undefined,
  isAuthenticated: boolean
): NextResponse {
  if (token && !isAuthenticated && request.cookies.get('has_session')?.value !== '1') {
    res.cookies.delete('access_token');
  }
  return res;
}

export function middleware(request: NextRequest) {
  const { pathname } = request.nextUrl;
  
  // Get the token from cookies or headers
  const token = request.cookies.get('access_token')?.value;
  const isAuthenticated = token ? isTokenValid(token) : false;
  // Access token expired but the refresh token is still alive: let the page
  // load so the client can refresh silently instead of forcing a re-login.
  const hasRenewableSession = !isAuthenticated && request.cookies.get('has_session')?.value === '1';
  const hasAdminAccess = token ? isUserAdmin(token) : false;
  const isVerified = token ? isUserVerified(token) : false;
  const tokenEmail = token ? getUserEmail(token) : null;

  // Check if the current route is protected or admin
  const isProtectedRoute = protectedRoutes.some(route => pathname.startsWith(route));
  const isAdminRoute = adminRoutes.some(route => pathname.startsWith(route));
  const isAuthRoute = authRoutes.some(route => pathname.startsWith(route));

  // If authenticated but not verified, block protected routes until email is verified.
  if (isAuthenticated && !isVerified && isProtectedRoute) {
    const url = new URL('/verify-email', request.url);
    if (tokenEmail) {
      url.searchParams.set('email', tokenEmail);
    }
    return NextResponse.redirect(url);
  }

  // Redirect to login if accessing admin route without admin role
  if (isAdminRoute) {
    if (!isAuthenticated && !hasRenewableSession) {
      const url = new URL('/login', request.url);
      // Only pass the pathname as redirect target (no query params that include
      // "redirect" — that pattern causes infinite nested redirect loops).
      url.searchParams.set('redirect', pathname);
      url.searchParams.set('error', 'admin_access_required');
      return withExpiredCookieCleanup(request, NextResponse.redirect(url), token, isAuthenticated);
    }
    if (isAuthenticated && !hasAdminAccess) {
      return NextResponse.redirect(new URL('/dashboard?error=unauthorized', request.url));
    }
  }

  // Redirect to login if accessing protected route without authentication
  if (isProtectedRoute && !isAuthenticated && !hasRenewableSession) {
    const url = new URL('/login', request.url);
    // Only preserve pathname — strip any query string that could carry nested
    // "redirect" params and cause infinite loops.
    url.searchParams.set('redirect', pathname);
    return withExpiredCookieCleanup(request, NextResponse.redirect(url), token, isAuthenticated);
  }

  // Redirect to dashboard if accessing auth routes while authenticated
  if (isAuthRoute && isAuthenticated) {
    if (!isVerified) {
      const url = new URL('/verify-email', request.url);
      if (tokenEmail) {
        url.searchParams.set('email', tokenEmail);
      }
      return NextResponse.redirect(url);
    }

    // If user was being redirected, honour that destination
    const redirect = request.nextUrl.searchParams.get('redirect');
    // Same-site paths only: "//host" and "/\\host" are protocol-relative.
    if (redirect && redirect.startsWith('/') && !redirect.startsWith('//') && !redirect.startsWith('/\\')) {
      // Sanitize: parse the redirect and strip any nested "redirect" params
      // to break potential loops
      const target = new URL(redirect, request.url);
      target.searchParams.delete('redirect');
      return NextResponse.redirect(target);
    }
    return NextResponse.redirect(new URL('/dashboard', request.url));
  }

  // Normal response — also clear expired cookies
  const response = NextResponse.next();
  return withExpiredCookieCleanup(request, response, token, isAuthenticated);
}

export const config = {
  matcher: [
    /*
     * Match all request paths except for the ones starting with:
     * - api (API routes)
     * - _next/static (static files)
     * - _next/image (image optimization files)
     * - favicon.ico (favicon file)
     * - public (public files)
     */
    '/((?!api|_next/static|_next/image|favicon.ico|public).*)',
  ],
};
