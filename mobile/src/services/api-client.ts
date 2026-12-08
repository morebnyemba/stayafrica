import axios, { AxiosInstance, AxiosError } from 'axios';
import AsyncStorage from '@react-native-async-storage/async-storage';
import * as SecureStore from 'expo-secure-store';
import { Platform } from 'react-native';
import type {
  User,
  Property,
  Booking,
  Review,
  Message,
  Conversation,
  UpdateProfileRequest,
  CreateBookingRequest,
  CreatePropertyRequest,
  UpdatePropertyRequest,
  SubmitReviewRequest,
  WalletBalance,
  Transaction,
  HostEarnings,
  Wallet,
  WithdrawalRequest,
  WithdrawalResponse,
  VerificationData,
  VerificationResponse,
  ApiListResponse,
  PaymentInitiationRequest,
  PaymentInitiationResponse,
  PaymentStatusResponse,
  BankAccount,
  CreateBankAccountRequest,
  HostAnalytics,
  PropertyPerformance,
  BookingCalendarEvent,
  UpcomingCheckin,
  PendingAction,
  Experience,
  ExperienceCategory,
  ExperienceBooking,
  AppNotification,
  NotificationPreference,
  PushTokenData,
} from '@/types';

const API_VERSION = process.env.EXPO_PUBLIC_API_VERSION || 'v1';
const DEFAULT_API_BASE = 'https://api.stayafrica.app/api';
const API_BASE_URL = `${process.env.EXPO_PUBLIC_API_BASE_URL || DEFAULT_API_BASE}/${API_VERSION}`;

// Secure storage wrapper that falls back to AsyncStorage on web
const secureStorage = {
  async setItemAsync(key: string, value: string): Promise<void> {
    if (Platform.OS === 'web') {
      await AsyncStorage.setItem(key, value);
    } else {
      await SecureStore.setItemAsync(key, value);
    }
  },
  async getItemAsync(key: string): Promise<string | null> {
    if (Platform.OS === 'web') {
      return await AsyncStorage.getItem(key);
    } else {
      return await SecureStore.getItemAsync(key);
    }
  },
  async deleteItemAsync(key: string): Promise<void> {
    if (Platform.OS === 'web') {
      await AsyncStorage.removeItem(key);
    } else {
      await SecureStore.deleteItemAsync(key);
    }
  },
};

export interface TokenResponse {
  access: string;
  refresh: string;
  user?: User;
  /** Set for 2FA accounts: no tokens yet, finish with the challenge. */
  two_factor_required?: boolean;
  email?: string;
  challenge?: string;
}

/** Thrown when the refresh token is rejected: the user must sign in again. */
export class SessionExpiredError extends Error {
  constructor() {
    super('Your session has expired. Please sign in again.');
    this.name = 'SessionExpiredError';
  }
}

/**
 * Turn any API error into a single user-facing sentence. Handles DRF field
 * errors, {detail}/{error}, and the backend's wrapped
 * {success:false, error:{detail}} shape.
 */
export function getApiErrorMessage(error: any, fallback = 'Something went wrong. Please try again.'): string {
  if (!error) return fallback;
  if (error instanceof SessionExpiredError) return error.message;
  if (error.code === 'ERR_NETWORK' || error.message === 'Network Error') {
    return 'Can’t reach StayAfrica. Check your internet connection and try again.';
  }
  if (error.code === 'ECONNABORTED') return 'The request timed out. Please try again.';
  const status = error.response?.status;
  if (status === 429) return 'Too many attempts. Please wait a minute and try again.';
  if (status >= 500) return 'Our servers are having trouble right now. Please try again shortly.';

  const first = (value: any): string | undefined => {
    if (value == null) return undefined;
    if (typeof value === 'string') return value;
    if (Array.isArray(value)) {
      for (const v of value) {
        const m = first(v);
        if (m) return m;
      }
      return undefined;
    }
    if (typeof value === 'object') {
      if ('success' in value && 'error' in value) return first(value.error);
      for (const key of ['detail', 'error', 'message', 'non_field_errors']) {
        const m = first(value[key]);
        if (m) return m;
      }
      for (const [key, v] of Object.entries(value)) {
        if (key === 'status_code' || key === 'code') continue;
        const m = first(v);
        if (m) return m;
      }
    }
    return undefined;
  };
  return first(error.response?.data) || (typeof error.message === 'string' && !error.response ? error.message : '') || fallback;
}

/** Field-level errors ({ phone_number: "..." }) from a DRF validation response. */
export function getApiFieldErrors(error: any): Record<string, string> {
  const out: Record<string, string> = {};
  let data = error?.response?.data;
  if (data && typeof data === 'object' && 'success' in data && data.error) data = data.error.detail ?? data.error;
  if (!data || typeof data !== 'object') return out;
  for (const [key, value] of Object.entries(data)) {
    if (['detail', 'error', 'message', 'non_field_errors', 'status_code'].includes(key)) continue;
    const msg = Array.isArray(value) ? value[0] : value;
    if (typeof msg === 'string') out[key] = msg;
  }
  return out;
}

class APIClient {
  public client: AxiosInstance;
  private refreshPromise: Promise<string> | null = null;
  private sessionExpiredHandler: (() => void) | null = null;

  /** Called when the session can no longer be renewed (auth context logs out). */
  setSessionExpiredHandler(handler: (() => void) | null) {
    this.sessionExpiredHandler = handler;
  }

  constructor() {
    this.client = axios.create({
      baseURL: API_BASE_URL,
      timeout: 30000,
      headers: {
        'Content-Type': 'application/json',
      },
    });

    // Request interceptor - add token (skip for auth endpoints)
    this.client.interceptors.request.use(
      async (config) => {
        const requestUrl = config.url || '';
        // Skip adding token for auth endpoints
        const isAuthEndpoint = requestUrl.includes('/auth/') || requestUrl.includes('/users/register');

        if (!isAuthEndpoint) {
          const token = await this.getAccessToken();
          if (token) {
            config.headers.Authorization = `Bearer ${token}`;
          }
        }
        return config;
      },
      (error) => Promise.reject(error)
    );

    // Response interceptor - handle 401
    this.client.interceptors.response.use(
      (response) => response,
      async (error: AxiosError) => {
        const originalRequest = error.config as any;
        const requestUrl = originalRequest?.url || '';

        // Skip token refresh for auth endpoints (login, register, refresh)
        const isAuthEndpoint = requestUrl.includes('/auth/') || requestUrl.includes('/users/register');

        if (error.response?.status === 401 && !originalRequest._retry && !isAuthEndpoint) {
          originalRequest._retry = true;

          try {
            const newToken = await this.refreshAccessToken();
            if (newToken) {
              originalRequest.headers.Authorization = `Bearer ${newToken}`;
              return this.client(originalRequest);
            }
          } catch (refreshError) {
            // Only end the session when the server rejected the refresh
            // token; a dropped connection must not log the user out.
            if (refreshError instanceof SessionExpiredError) {
              await this.clearTokens();
              this.sessionExpiredHandler?.();
            }
            return Promise.reject(error); // Return original error, not refresh error
          }
        }

        return Promise.reject(error);
      }
    );
  }

  async login(email: string, password: string): Promise<TokenResponse> {
    const response = await this.client.post('/auth/login/', {
      email,
      password,
    });

    // Check if 2FA is required
    if (response.data?.two_factor_required) {
      return response.data; // Return without saving tokens — caller must verify 2FA
    }

    const { access, refresh } = response.data || {};
    if (access && refresh) {
      await this.saveTokens(String(access), String(refresh));
    }
    return response.data;
  }

  /**
   * Second sign-in step for 2FA accounts. `challenge` comes from the first
   * step (password or Google/Facebook/Apple sign-in), so the app never keeps
   * the user's password.
   */
  async completeTwoFactorLogin(
    challenge: string,
    proof: { token: string } | { backup_code: string },
  ): Promise<TokenResponse> {
    const response = await this.client.post('/auth/login/2fa/', { challenge, ...proof });
    const { access, refresh } = response.data || {};
    if (access && refresh) {
      await this.saveTokens(String(access), String(refresh));
    }
    return response.data;
  }

  async register(userData: any): Promise<TokenResponse> {
    const response = await this.client.post('/users/register/', userData);
    const { access, refresh } = response.data || {};
    if (access && refresh) {
      await this.saveTokens(String(access), String(refresh));
    }
    return response.data;
  }

  async refreshAccessToken(): Promise<string> {
    if (this.refreshPromise) {
      return this.refreshPromise;
    }

    this.refreshPromise = (async () => {
      const refreshToken = await this.getRefreshToken();
      if (!refreshToken) {
        throw new SessionExpiredError();
      }

      let response;
      try {
        response = await this.client.post('/auth/refresh/', { refresh: refreshToken });
      } catch (err: any) {
        const status = err?.response?.status;
        if (status === 400 || status === 401) throw new SessionExpiredError();
        throw err;
      }

      const { access, refresh } = response.data || {};
      if (!access) throw new SessionExpiredError();
      // The backend rotates refresh tokens: always keep the newest one.
      await this.saveTokens(String(access), refresh ? String(refresh) : refreshToken);
      return String(access);
    })();

    try {
      return await this.refreshPromise;
    } finally {
      this.refreshPromise = null;
    }
  }

  async saveTokens(accessToken: string, refreshToken: string): Promise<void> {
    // Ensure tokens are strings before saving
    if (accessToken && typeof accessToken === 'string') {
      await secureStorage.setItemAsync('accessToken', accessToken);
    }
    if (refreshToken && typeof refreshToken === 'string') {
      await secureStorage.setItemAsync('refreshToken', refreshToken);
    }
  }

  async getAccessToken(): Promise<string | null> {
    return await secureStorage.getItemAsync('accessToken');
  }

  async getRefreshToken(): Promise<string | null> {
    return await secureStorage.getItemAsync('refreshToken');
  }

  async clearTokens(): Promise<void> {
    await Promise.all([
      secureStorage.deleteItemAsync('accessToken'),
      secureStorage.deleteItemAsync('refreshToken'),
    ]);
  }

  /** True when we hold a session that can be used or renewed. */
  async hasValidToken(): Promise<boolean> {
    const [access, refresh] = await Promise.all([this.getAccessToken(), this.getRefreshToken()]);
    return !!(access || refresh);
  }

  // Properties
  async getProperties(params?: {
    search?: string;
    property_type?: string;
    city?: string;
    country?: string;
    ordering?: string;
    page?: number;
    page_size?: number;
    min_price?: number;
    max_price?: number;
    min_rating?: number;
    guests?: number;
    amenities?: string;
    check_in?: string;
    check_out?: string;
    latitude?: number;
    longitude?: number;
    radius_km?: number;
  }): Promise<ApiListResponse<Property>> {
    return (await this.client.get('/properties/', { params })).data;
  }

  async getNearbyProperties(
    latitude: number,
    longitude: number,
    radius: number
  ): Promise<ApiListResponse<Property>> {
    return (
      await this.client.get('/properties/', {
        params: { latitude, longitude, radius },
      })
    ).data;
  }

  async getPropertyById(id: string): Promise<Property> {
    return (await this.client.get(`/properties/${id}/`)).data;
  }

  async getHostPropertyById(id: string): Promise<Property> {
    return (await this.client.get(`/properties/${id}/host_detail/`)).data;
  }

  async getAmenities(): Promise<any[]> {
    const response = await this.client.get('/amenities/');
    const payload = Array.isArray(response.data?.results) ? response.data.results : response.data;
    return Array.isArray(payload) ? payload : [];
  }

  async uploadPropertyImages(propertyId: string, formData: FormData): Promise<any> {
    return (
      await this.client.post(`/properties/${propertyId}/upload_images/`, formData, {
        headers: {
          'Content-Type': 'multipart/form-data',
        },
      })
    ).data;
  }

  async deletePropertyImage(propertyId: string, imageId: number): Promise<any> {
    return (await this.client.post(`/properties/${propertyId}/delete_image/`, { image_id: imageId })).data;
  }

  // Bookings
  async getBookings(status?: string): Promise<ApiListResponse<Booking>> {
    return (
      await this.client.get('/bookings/', {
        params: { status },
      })
    ).data;
  }

  async getBookingById(id: string): Promise<Booking> {
    return (await this.client.get(`/bookings/${id}/`)).data;
  }

  async createBooking(data: CreateBookingRequest): Promise<Booking> {
    return (await this.client.post('/bookings/', data)).data;
  }

  async cancelBooking(id: string): Promise<{ message: string; booking: Booking }> {
    return (await this.client.post(`/bookings/${id}/cancel/`)).data;
  }

  async approveBooking(id: string): Promise<{ message: string; booking: Booking }> {
    return (await this.client.post(`/bookings/${id}/approve/`)).data;
  }

  async checkInBooking(id: string, data?: { check_in_instructions?: string; access_code?: string }): Promise<{ status: string; booking_ref: string; checked_in_at: string }> {
    return (await this.client.post(`/bookings/${id}/checkin/`, data || {})).data;
  }

  async checkOutBooking(id: string): Promise<{ status: string; booking_ref: string; checked_out_at: string }> {
    return (await this.client.post(`/bookings/${id}/checkout/`)).data;
  }

  async completeBooking(id: string): Promise<{ status: string; booking_ref: string }> {
    return (await this.client.post(`/bookings/${id}/complete/`)).data;
  }

  async updateCheckInInfo(id: string, data: { check_in_instructions?: string; access_code?: string }): Promise<{ check_in_instructions: string; access_code: string }> {
    return (await this.client.patch(`/bookings/${id}/check-in-info/`, data)).data;
  }

  // User
  async getUserProfile(): Promise<User> {
    return (await this.client.get('/users/profile/')).data;
  }

  async updateUserProfile(data: UpdateProfileRequest): Promise<User> {
    return (await this.client.patch('/users/profile/', data)).data;
  }

  // Messages
  async getConversations(): Promise<any> {
    try {
      return (await this.client.get('/messaging/conversations/')).data;
    } catch (error: any) {
      if (error?.response?.status === 404) {
        return { results: [] };
      }
      throw error;
    }
  }

  async getConversationMessages(conversationId: string): Promise<any> {
    try {
      return (
        await this.client.get('/messaging/messages/', {
          params: { conversation: conversationId },
        })
      ).data;
    } catch (error: any) {
      if (error?.response?.status === 404) {
        return { results: [] };
      }
      throw error;
    }
  }

  async createConversation(data: {
    participants?: number[];
    property?: string | number;
    booking?: string | number;
    subject?: string;
    initial_message?: string;
    metadata?: any;
  }): Promise<any> {
    try {
      return (
        await this.client.post('/messaging/conversations/', data)
      ).data;
    } catch (error: any) {
      if (error?.response?.status === 404) {
        return null;
      }
      throw error;
    }
  }

  async sendMessage(conversationId: string, receiverId: string, message: string): Promise<any> {
    return (
      await this.client.post('/messaging/messages/', {
        conversation: conversationId,
        receiver: receiverId,
        text: message,
      })
    ).data;
  }

  async markConversationAsRead(conversationId: string): Promise<any> {
    return (
      await this.client.post(`/messaging/conversations/${conversationId}/mark_as_read/`)
    ).data;
  }

  async archiveConversation(conversationId: string): Promise<any> {
    return (
      await this.client.post(`/messaging/conversations/${conversationId}/archive/`)
    ).data;
  }

  async preApproveConversation(conversationId: string): Promise<any> {
    return (
      await this.client.post(`/messaging/conversations/${conversationId}/pre_approve/`)
    ).data;
  }

  async editMessage(messageId: string, text: string): Promise<any> {
    return (
      await this.client.put(`/messaging/messages/${messageId}/edit/`, { text })
    ).data;
  }

  async deleteMessage(messageId: string): Promise<any> {
    return (
      await this.client.delete(`/messaging/messages/${messageId}/`)
    ).data;
  }

  async getTotalUnreadCount(): Promise<{ unread_count: number }> {
    try {
      return (
        await this.client.get('/messaging/conversations/unread_count/')
      ).data;
    } catch (error: any) {
      if (error?.response?.status === 404) {
        return { unread_count: 0 };
      }
      throw error;
    }
  }

  // Reviews
  async submitReview(bookingId: string, data: SubmitReviewRequest): Promise<Review> {
    return (await this.client.post(`/reviews/`, { booking_id: bookingId, ...data })).data;
  }

  async getPropertyReviews(propertyId: string): Promise<ApiListResponse<Review>> {
    return (await this.client.get(`/reviews/`, { params: { property_id: propertyId } })).data;
  }

  async getHostReviews(): Promise<ApiListResponse<Review>> {
    return (await this.client.get(`/reviews/`)).data;
  }

  async getHostReviewStats(hostId: string): Promise<any> {
    return (await this.client.get(`/reviews/host_stats/`, { params: { host_id: hostId } })).data;
  }

  async respondToReview(reviewId: string, response: string): Promise<Review> {
    return (await this.client.post(`/reviews/${reviewId}/respond/`, { response })).data;
  }

  async voteReview(reviewId: string, voteType: 'helpful' | 'unhelpful'): Promise<any> {
    return (await this.client.post(`/reviews/${reviewId}/vote/`, { vote_type: voteType })).data;
  }

  // Tax Reports
  async getHostTaxSummary(year?: number): Promise<any> {
    const params = year ? { year } : {};
    return (await this.client.get(`/tax/reports/host_summary/`, { params })).data;
  }

  // Messaging Automation
  async getMessageTemplates(): Promise<ApiListResponse<any>> {
    return (await this.client.get('/messaging/templates/')).data;
  }

  async createMessageTemplate(data: any): Promise<any> {
    return (await this.client.post('/messaging/templates/', data)).data;
  }

  async updateMessageTemplate(id: string, data: any): Promise<any> {
    return (await this.client.patch(`/messaging/templates/${id}/`, data)).data;
  }

  async deleteMessageTemplate(id: string): Promise<void> {
    return (await this.client.delete(`/messaging/templates/${id}/`)).data;
  }

  async getAutomatedMessages(): Promise<ApiListResponse<any>> {
    return (await this.client.get('/messaging/automated-messages/')).data;
  }

  async updateAutomatedMessage(id: string, data: any): Promise<any> {
    return (await this.client.patch(`/messaging/automated-messages/${id}/`, data)).data;
  }

  async getQuickReplies(): Promise<ApiListResponse<any>> {
    return (await this.client.get('/messaging/quick-replies/')).data;
  }

  async createQuickReply(data: any): Promise<any> {
    return (await this.client.post('/messaging/quick-replies/', data)).data;
  }

  async deleteQuickReply(id: string): Promise<void> {
    return (await this.client.delete(`/messaging/quick-replies/${id}/`)).data;
  }

  async getHostMessageSettings(): Promise<any> {
    return (await this.client.get('/messaging/settings/')).data;
  }

  async updateHostMessageSettings(data: any): Promise<any> {
    return (await this.client.patch('/messaging/settings/', data)).data;
  }

  // Wishlist (saved properties)
  async getWishlist(): Promise<ApiListResponse<Property>> {
    return (await this.client.get('/properties/saved/')).data;
  }

  async addToWishlist(propertyId: string): Promise<{ message: string }> {
    return (await this.client.post('/properties/saved/', { property_id: propertyId })).data;
  }

  async removeFromWishlist(propertyId: string): Promise<void> {
    return (await this.client.delete(`/properties/${propertyId}/saved/`)).data;
  }

  // Host - Properties
  async getHostProperties(): Promise<ApiListResponse<Property>> {
    return (await this.client.get('/properties/host_properties/')).data;
  }

  async createProperty(data: CreatePropertyRequest): Promise<Property> {
    return (await this.client.post('/properties/', data)).data;
  }

  async updateProperty(id: string, data: UpdatePropertyRequest): Promise<Property> {
    return (await this.client.patch(`/properties/${id}/`, data)).data;
  }

  async deleteProperty(id: string): Promise<void> {
    return (await this.client.delete(`/properties/${id}/`)).data;
  }

  // Host - Analytics & Dashboard
  async getHostAnalytics(): Promise<HostAnalytics> {
    return (await this.client.get('/properties/host_analytics/')).data;
  }

  async getHostEarnings(period: string = 'month'): Promise<HostEarnings> {
    return (await this.client.get('/properties/host_earnings/', { params: { period } })).data;
  }

  async getPropertyPerformance(): Promise<ApiListResponse<PropertyPerformance>> {
    return (await this.client.get('/properties/property_performance/')).data;
  }

  async getBookingCalendar(propertyId: string, start?: string, end?: string): Promise<ApiListResponse<BookingCalendarEvent>> {
    return (await this.client.get(`/properties/${propertyId}/booking_calendar/`, {
      params: { start, end },
    })).data;
  }

  async getUpcomingCheckins(days: number = 7): Promise<ApiListResponse<UpcomingCheckin>> {
    return (await this.client.get('/properties/upcoming_checkins/', { params: { days } })).data;
  }

  async getPendingActions(): Promise<ApiListResponse<PendingAction>> {
    return (await this.client.get('/properties/pending_actions/')).data;
  }

  async getInstantBookingInfo(propertyId: string): Promise<any> {
    return (await this.client.get(`/properties/${propertyId}/instant_booking_info/`)).data;
  }

  async toggleInstantBooking(propertyId: string, data: { enabled: boolean; requirements?: any }): Promise<any> {
    return (await this.client.post(`/properties/${propertyId}/toggle_instant_booking/`, data)).data;
  }

  async getNearbyPOIs(propertyId: string, params?: { radius?: number; poi_type?: string }): Promise<any> {
    return (await this.client.get(`/properties/${propertyId}/nearby_pois/`, { params })).data;
  }

  async getLocationSuggestions(query: string): Promise<any> {
    return (await this.client.get('/properties/location_suggestions/', { params: { q: query } })).data;
  }

  // Host - Bookings
  async getHostBookings(): Promise<ApiListResponse<Booking>> {
    return (await this.client.get('/bookings/')).data;
  }

  // Wallet/Payments
  async getWalletBalance(): Promise<WalletBalance> {
    return (await this.client.get('/wallets/my_wallet/')).data;
  }

  async getTransactions(): Promise<ApiListResponse<Transaction>> {
    return (await this.client.get('/transactions/')).data;
  }

  async withdrawFunds(amount: number): Promise<{ message: string; balance: number }> {
    return (await this.client.post('/withdrawals/', { amount })).data;
  }

  // Payment initiation for bookings
  async initiatePayment(bookingId: string, provider: string): Promise<PaymentInitiationResponse> {
    return (await this.client.post('/payments/initiate/', {
      booking_id: bookingId,
      provider,
      source: 'mobile',
    })).data;
  }

  async getPaymentStatus(paymentId: string): Promise<PaymentStatusResponse> {
    return (await this.client.get(`/payments/${paymentId}/`)).data;
  }

  async capturePaypalOrder(orderId: string): Promise<{
    status: string;
    payment_status: string;
    capture_id?: string;
    gateway_ref: string;
    error?: string;
  }> {
    return (await this.client.post('/payments/capture-paypal/', { order_id: orderId })).data;
  }

  // Payment history
  async getPaymentHistory(params?: any): Promise<ApiListResponse<Payment>> {
    return (await this.client.get('/payments/', { params })).data;
  }

  // Get available payment providers for user's country
  async getAvailableProviders(country?: string): Promise<{
    providers: { id: string; name: string; category: string }[];
    country: string;
  }> {
    return (await this.client.get('/payments/providers/', { params: { country } })).data;
  }

  // Fee configuration
  async getFeeConfiguration(): Promise<{
    commission_rate: number;
    service_fee: number;
    default_currency: string;
    max_advance_booking_days: number;
    max_stay_duration_days: number;
    review_window_days: number;
  }> {
    return (await this.client.get('/admin/config/fees/')).data;
  }

  // Unavailable dates for a property (for calendar blocking)
  async getUnavailableDates(propertyId: string, start?: string, end?: string): Promise<{
    property_id: number;
    start: string;
    end: string;
    unavailable_dates: string[];
  }> {
    return (await this.client.get(`/properties/${propertyId}/unavailable-dates/`, {
      params: { start, end },
    })).data;
  }

  // Bank accounts
  async getBankAccounts(): Promise<ApiListResponse<BankAccount>> {
    return (await this.client.get('/bank-accounts/')).data;
  }

  async createBankAccount(data: CreateBankAccountRequest): Promise<BankAccount> {
    return (await this.client.post('/bank-accounts/', data)).data;
  }

  async updateBankAccount(accountId: string, data: Partial<CreateBankAccountRequest>): Promise<BankAccount> {
    return (await this.client.patch(`/bank-accounts/${accountId}/`, data)).data;
  }

  async deleteBankAccount(accountId: string): Promise<void> {
    return (await this.client.delete(`/bank-accounts/${accountId}/`)).data;
  }

  async setPrimaryBankAccount(accountId: string): Promise<BankAccount> {
    return (await this.client.post(`/bank-accounts/${accountId}/set_primary/`)).data;
  }

  // Wallet management
  async getMyWallet(): Promise<Wallet> {
    return (await this.client.get('/wallets/my_wallet/')).data;
  }

  async getWalletTransactions(walletId: string, params?: any): Promise<ApiListResponse<Transaction>> {
    return (await this.client.get(`/wallets/${walletId}/transactions/`, { params })).data;
  }

  // Withdrawals
  async getWithdrawals(params?: any): Promise<ApiListResponse<WithdrawalResponse>> {
    return (await this.client.get('/withdrawals/', { params })).data;
  }

  async initiateWithdrawal(data: WithdrawalRequest): Promise<WithdrawalResponse> {
    return (await this.client.post('/withdrawals/', data)).data;
  }

  // Two-Factor Authentication
  async get2FAStatus(): Promise<{
    two_factor_enabled: boolean;
    /** False for Google/Facebook/Apple accounts: confirm changes with a code. */
    has_password: boolean;
    backup_codes_remaining: number;
  }> {
    return (await this.client.get('/2fa/status/')).data;
  }

  async setup2FA(): Promise<{
    secret: string;
    qr_code: string;
    backup_codes: string[];
    message: string;
  }> {
    return (await this.client.post('/2fa/setup/')).data;
  }

  async enable2FA(token: string): Promise<{ message: string; two_factor_enabled: boolean }> {
    return (await this.client.post('/2fa/enable/', { token })).data;
  }

  /** Confirm with the account password, or an authenticator code for accounts without one. */
  async disable2FA(confirm: { password: string } | { token: string }): Promise<{ message: string; two_factor_enabled: boolean }> {
    return (await this.client.post('/2fa/disable/', confirm)).data;
  }

  async verify2FAToken(token: string): Promise<{ message: string; valid: boolean }> {
    return (await this.client.post('/2fa/verify/', { token })).data;
  }

  async regenerateBackupCodes(
    confirm: { password: string } | { token: string },
  ): Promise<{ message: string; backup_codes: string[] }> {
    return (await this.client.post('/2fa/backup-codes/regenerate/', confirm)).data;
  }

  // Experiences - Guest
  async getExperiences(params?: any): Promise<ApiListResponse<Experience>> {
    return (await this.client.get('/experiences/', { params })).data;
  }

  async getExperienceById(id: string): Promise<Experience> {
    return (await this.client.get(`/experiences/${id}/`)).data;
  }

  async getExperienceCategories(): Promise<ExperienceCategory[]> {
    const res = (await this.client.get('/categories/')).data;
    return Array.isArray(res) ? res : res.results ?? [];
  }

  async getExperienceAvailability(id: string): Promise<any> {
    return (await this.client.get(`/experiences/${id}/availability/`)).data;
  }

  async getNearbyExperiences(lat: number, lng: number, radius: number = 50): Promise<ApiListResponse<Experience>> {
    return (await this.client.get('/experiences/nearby/', { params: { lat, lng, radius } })).data;
  }

  async bookExperience(data: {
    experience: string;
    booking_date: string;
    num_participants: number;
    special_requests?: string;
  }): Promise<ExperienceBooking> {
    return (await this.client.post('/experience-bookings/', data)).data;
  }

  async getExperienceBookings(params?: any): Promise<ApiListResponse<ExperienceBooking>> {
    return (await this.client.get('/experience-bookings/', { params })).data;
  }

  async cancelExperienceBooking(id: number): Promise<ExperienceBooking> {
    return (await this.client.post(`/experience-bookings/${id}/cancel/`)).data;
  }

  // Experiences - Host
  async getHostExperiences(params?: any): Promise<ApiListResponse<Experience>> {
    return (await this.client.get('/experiences/mine/', { params })).data;
  }

  async createExperience(data: FormData | Record<string, any>): Promise<Experience> {
    const headers = data instanceof FormData ? { 'Content-Type': 'multipart/form-data' } : {};
    return (await this.client.post('/experiences/', data, { headers })).data;
  }

  async updateExperience(id: string, data: FormData | Record<string, any>): Promise<Experience> {
    const headers = data instanceof FormData ? { 'Content-Type': 'multipart/form-data' } : {};
    return (await this.client.patch(`/experiences/${id}/`, data, { headers })).data;
  }

  async deleteExperience(id: string): Promise<void> {
    return (await this.client.delete(`/experiences/${id}/`)).data;
  }

  async getHostExperienceBookings(params?: any): Promise<ApiListResponse<ExperienceBooking>> {
    return (await this.client.get('/experience-bookings/', { params: { ...params, role: 'host' } })).data;
  }

  async confirmExperienceBooking(id: number): Promise<ExperienceBooking> {
    return (await this.client.post(`/experience-bookings/${id}/confirm/`)).data;
  }

  async completeExperienceBooking(id: number): Promise<ExperienceBooking> {
    return (await this.client.post(`/experience-bookings/${id}/complete/`)).data;
  }

  // ── Notifications ──────────────────────────────────────────────────────

  async getNotifications(params?: { page?: number }): Promise<ApiListResponse<AppNotification>> {
    return (await this.client.get('/notifications/', { params })).data;
  }

  async getUnreadNotificationCount(): Promise<{ unread_count: number }> {
    return (await this.client.get('/notifications/unread_count/')).data;
  }

  async markNotificationRead(id: string): Promise<AppNotification> {
    return (await this.client.post(`/notifications/${id}/mark_read/`)).data;
  }

  async markAllNotificationsRead(): Promise<{ message: string }> {
    return (await this.client.post('/notifications/mark_all_read/')).data;
  }

  // ── Notification Preferences ────────────────────────────────────────────

  async getNotificationPreferences(): Promise<NotificationPreference> {
    return (await this.client.get('/preferences/')).data;
  }

  async updateNotificationPreferences(data: Partial<NotificationPreference>): Promise<NotificationPreference> {
    return (await this.client.put('/preferences/', data)).data;
  }

  // ── Travel Preferences ────────────────────────────────────────────────

  async getUserPreferences(): Promise<any> {
    return (await this.client.get('/preferences/my_preferences/')).data;
  }

  async updateUserPreferences(data: any): Promise<any> {
    return (await this.client.post('/preferences/update_preferences/', data)).data;
  }

  // ── Push Tokens ────────────────────────────────────────────────────────

  async registerPushToken(data: PushTokenData): Promise<any> {
    return (await this.client.post('/tokens/', data)).data;
  }

  async deactivatePushToken(tokenId: string): Promise<any> {
    return (await this.client.post(`/tokens/${tokenId}/deactivate/`)).data;
  }

  async deactivateAllPushTokens(): Promise<any> {
    return (await this.client.post('/tokens/deactivate-all/')).data;
  }

  // ── Identity Verification ─────────────────────────────────────────────

  async uploadVerificationFile(fileUri: string, fileName?: string): Promise<{ url: string; path: string }> {
    const formData = new FormData();
    const ext = fileUri.split('.').pop()?.toLowerCase() || 'jpg';
    const mimeType = ext === 'png' ? 'image/png' : 'image/jpeg';
    formData.append('file', {
      uri: fileUri,
      name: fileName || `document.${ext}`,
      type: mimeType,
    } as any);
    const response = await this.client.post('/users/verification/upload/', formData, {
      headers: { 'Content-Type': 'multipart/form-data' },
    });
    return response.data;
  }

  async submitVerification(data: {
    document_type: string;
    document_number: string;
    issued_country: string;
    expiry_date?: string | null;
    front_image: string;
    back_image?: string | null;
    selfie_image: string;
  }): Promise<any> {
    return (await this.client.post('/users/verification/', data)).data;
  }

  async getVerificationStatus(): Promise<{
    has_verification: boolean;
    is_verified: boolean;
    is_identity_verified?: boolean;
    email_verified?: boolean;
    status?: string;
    verification?: any;
  }> {
    return (await this.client.get('/users/verification/current_status/')).data;
  }

  // Generic request method
  get<T = any>(url: string, config?: any) {
    return this.client.get<T>(url, config);
  }

  post<T = any>(url: string, data?: any, config?: any) {
    return this.client.post<T>(url, data, config);
  }

  put<T = any>(url: string, data?: any, config?: any) {
    return this.client.put<T>(url, data, config);
  }

  patch<T = any>(url: string, data?: any, config?: any) {
    return this.client.patch<T>(url, data, config);
  }

  delete<T = any>(url: string, config?: any) {
    return this.client.delete<T>(url, config);
  }
}

export const apiClient = new APIClient();
