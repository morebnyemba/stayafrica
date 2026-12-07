import { NextResponse } from 'next/server';

export async function POST() {
  const response = NextResponse.json({ ok: true });
  const secure = process.env.NODE_ENV === 'production';

  for (const name of ['access_token', 'has_session']) {
    response.cookies.set({ name, value: '', path: '/', maxAge: 0, sameSite: 'lax', secure });
  }

  return response;
}
