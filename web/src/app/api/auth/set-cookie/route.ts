import { NextResponse } from 'next/server';

const DAY = 60 * 60 * 24;

/**
 * Mirrors the access token into a cookie so middleware can gate routes, and
 * sets a `has_session` hint that lives as long as the refresh token. The hint
 * lets middleware allow protected pages through while the client silently
 * refreshes an expired access token, instead of bouncing to /login.
 */
export async function POST(req: Request) {
  try {
    const { token, sessionMaxAge } = await req.json();
    if (!token || typeof token !== 'string' || token.split('.').length !== 3) {
      return NextResponse.json({ ok: false, error: 'Missing token' }, { status: 400 });
    }

    const maxAge =
      typeof sessionMaxAge === 'number' && sessionMaxAge > 0 ? Math.min(sessionMaxAge, 30 * DAY) : 7 * DAY;
    const secure = process.env.NODE_ENV === 'production';
    const response = NextResponse.json({ ok: true });

    response.cookies.set({ name: 'access_token', value: token, path: '/', maxAge, sameSite: 'lax', secure });
    response.cookies.set({ name: 'has_session', value: '1', path: '/', maxAge, sameSite: 'lax', secure });

    return response;
  } catch {
    return NextResponse.json({ ok: false, error: 'Invalid request' }, { status: 400 });
  }
}
