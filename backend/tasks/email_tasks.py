"""
Email tasks for async processing
Supports both environment variable and database-based SMTP configuration.
"""
from celery import shared_task
from django.core.mail import send_mail, EmailMultiAlternatives, get_connection
from django.conf import settings
from django.template.loader import render_to_string
from django.template import TemplateDoesNotExist
from django.utils.html import strip_tags
from datetime import datetime
import logging
import re

logger = logging.getLogger(__name__)


def _is_console_email_backend(connection=None):
    """Detect whether the effective email backend is the Django console backend."""
    backend_path = None
    if connection is not None:
        backend_path = connection.__class__.__module__
    if not backend_path:
        backend_path = getattr(settings, 'EMAIL_BACKEND', '')
    return 'console' in str(backend_path).lower()


def _log_console_email_preview(subject, recipient_list, text_content=None, html_content=None, context=None):
    """Print full email content to app logs in console-email mode for local verification."""
    try:
        lines = [
            '=== EMAIL PREVIEW (console backend) ===',
            f'Subject: {subject}',
            f'To: {", ".join(recipient_list)}',
        ]

        if isinstance(context, dict):
            verification_url = context.get('verification_url')
            reset_url = context.get('reset_url')
            if verification_url:
                lines.append(f'Verification URL: {verification_url}')
            if reset_url:
                lines.append(f'Password Reset URL: {reset_url}')

        if text_content:
            lines.append('Text Body:')
            lines.append(text_content.strip())

        if html_content:
            lines.append('HTML Body:')
            lines.append(html_content.strip())

        lines.append('=== END EMAIL PREVIEW ===')
        logger.info('\n'.join(lines))
    except Exception as e:
        logger.warning(f'Failed to log console email preview: {e}')


def _get_base_context():
    """Get base context for email templates"""
    frontend_url = getattr(settings, 'FRONTEND_URL', 'https://stayafrica.app').rstrip('/')
    return {
        'frontend_url': frontend_url,
        # Static assets always come from the canonical public site, even when a
        # link in the email points at another allow-listed environment.
        'asset_url': getattr(settings, 'EMAIL_ASSET_URL', frontend_url).rstrip('/'),
        'support_email': getattr(settings, 'SUPPORT_EMAIL', 'support@stayafrica.com'),
        'year': datetime.now().year,
    }


def _plain_text_fallback(html_content):
    """Readable plain text from HTML when no .txt template exists."""
    text = re.sub(r'(?is)<(style|head|script)[^>]*>.*?</\1>', '', html_content)
    text = re.sub(r'(?i)<br\s*/?>|</p>|</tr>|</h[1-6]>|</li>', '\n', text)
    text = strip_tags(text)
    text = '\n'.join(line.strip() for line in text.splitlines())
    return re.sub(r'\n{3,}', '\n\n', text).strip()


def render_email(template_name, context):
    """Render (html, text) for emails/<template_name>.html and optional .txt."""
    full_context = {**_get_base_context(), **context}
    html_content = render_to_string(f'emails/{template_name}.html', full_context)
    try:
        text_content = render_to_string(f'emails/{template_name}.txt', full_context).strip()
    except TemplateDoesNotExist:
        text_content = _plain_text_fallback(html_content)
    return html_content, text_content, full_context


def deliver_email(template_name, subject, recipient_list, context):
    """Render and send a templated email synchronously. Raises on SMTP failure."""
    html_content, text_content, full_context = render_email(template_name, context)
    connection, from_email = _get_email_config()
    msg = EmailMultiAlternatives(
        subject,
        text_content,
        from_email,
        recipient_list,
        connection=connection,
    )
    msg.attach_alternative(html_content, 'text/html')
    msg.send()

    if _is_console_email_backend(connection):
        _log_console_email_preview(
            subject,
            recipient_list,
            text_content=text_content,
            html_content=None,
            context=full_context,
        )
    logger.info("Templated email '%s' sent to %d recipient(s)", template_name, len(recipient_list))
    return True


def _get_email_config():
    """
    Get email configuration from database if available.
    Returns tuple of (connection, from_email) or (None, settings.EMAIL_HOST_USER)
    """
    try:
        from apps.notifications.models import EmailConfiguration
        config = EmailConfiguration.objects.filter(is_active=True).first()
        if config:
            connection = get_connection(
                backend=config.backend,
                host=config.host,
                port=config.port,
                username=config.username,
                password=config.password,
                use_tls=config.get_use_tls(),
                use_ssl=config.get_use_ssl(),
                fail_silently=config.fail_silently,
                timeout=config.timeout,
            )
            from_email = f'{config.default_from_name} <{config.default_from_email}>'
            return connection, from_email
    except Exception as e:
        logger.debug(f"Could not load email config from database: {e}")
    
    # EMAIL_HOST_USER is an SMTP login (e.g. "apikey" on SendGrid), not a valid sender.
    return None, settings.DEFAULT_FROM_EMAIL


@shared_task(bind=True, max_retries=3)
def send_email_async(self, subject, message, recipient_list, html_message=None):
    """
    Async task for sending emails via Celery
    Retries up to 3 times on failure with exponential backoff
    """
    try:
        connection, from_email = _get_email_config()
        
        if html_message:
            msg = EmailMultiAlternatives(
                subject, 
                message, 
                from_email, 
                recipient_list,
                connection=connection
            )
            msg.attach_alternative(html_message, "text/html")
            msg.send()
        else:
            if connection:
                send_mail(subject, message, from_email, recipient_list, connection=connection)
            else:
                send_mail(subject, message, from_email, recipient_list)

        if _is_console_email_backend(connection):
            _log_console_email_preview(
                subject,
                recipient_list,
                text_content=message,
                html_content=html_message,
            )
        
        logger.info(f"Email sent successfully to {recipient_list}")
        return True
    except Exception as exc:
        logger.error(f"Error sending email to {recipient_list}: {str(exc)}")
        # Retry with exponential backoff
        raise self.retry(exc=exc, countdown=60 * (2 ** self.request.retries))


@shared_task(bind=True, max_retries=3)
def send_templated_email(self, template_name, subject, recipient_list, context):
    """Send an email using an HTML (+ optional .txt) template, retrying on failure."""
    try:
        return deliver_email(template_name, subject, recipient_list, context)
    except Exception as exc:
        logger.error(f"Error sending templated email '{template_name}': {exc}")
        raise self.retry(exc=exc, countdown=60 * (2 ** self.request.retries))


def build_verification_email(user, frontend_url=None):
    """Issue a fresh link + code for ``user`` and return the template context."""
    from apps.users.email_tokens import (
        EMAIL_VERIFICATION_TIMEOUT,
        email_verification_tokens,
        encode_uid,
        issue_verification_code,
    )

    base_url = (frontend_url or settings.FRONTEND_URL).rstrip('/')
    token = email_verification_tokens.make_token(user)
    return {
        'user_name': user.first_name or user.email.split('@')[0],
        'user_email': user.email,
        'verification_url': f"{base_url}/verify/{encode_uid(user)}/{token}",
        'verification_code': issue_verification_code(user),
        'expiry_hours': EMAIL_VERIFICATION_TIMEOUT // 3600,
    }


def deliver_verification_email(user_id, frontend_url=None):
    """Synchronously send the verification email. Returns True if sent."""
    from apps.users.models import User

    user = User.objects.filter(id=user_id).first()
    if not user:
        logger.error(f"User with id {user_id} not found")
        return False
    if user.is_verified:
        return False
    context = build_verification_email(user, frontend_url=frontend_url)
    deliver_email(
        'verification_email',
        f"{context['verification_code']} is your StayAfrica verification code",
        [user.email],
        context,
    )
    return True


@shared_task(bind=True, max_retries=3)
def send_verification_email(self, user_id, frontend_url=None):
    """Send email verification link + code to user."""
    try:
        deliver_verification_email(user_id, frontend_url=frontend_url)
    except Exception as exc:
        logger.error(f"Error sending verification email to user {user_id}: {exc}")
        raise self.retry(exc=exc, countdown=60 * (2 ** self.request.retries))


@shared_task
def send_booking_confirmation_email(booking_id):
    """Send booking confirmation email to guest and host using HTML templates"""
    from apps.bookings.models import Booking
    
    try:
        booking = Booking.objects.select_related(
            'guest', 'rental_property', 'rental_property__host'
        ).get(id=booking_id)
        
        # Email to guest
        guest_context = {
            'guest_name': booking.guest.first_name or booking.guest.email.split('@')[0],
            'booking_ref': booking.booking_ref,
            'property_title': booking.rental_property.title,
            'property_location': f"{booking.rental_property.city}, {booking.rental_property.country}",
            'check_in': booking.check_in.strftime('%B %d, %Y'),
            'check_out': booking.check_out.strftime('%B %d, %Y'),
            'num_guests': booking.number_of_guests,
            'currency': booking.currency,
            'total_amount': f"{booking.grand_total:,.2f}",
            'booking_url': f"{settings.FRONTEND_URL}/bookings/{booking.id}",
        }
        
        send_templated_email.delay(
            'booking_confirmation',
            f'Booking Confirmed - {booking.booking_ref}',
            [booking.guest.email],
            guest_context
        )
        
        # Email to host
        host_context = {
            'host_name': booking.rental_property.host.first_name or booking.rental_property.host.email.split('@')[0],
            'booking_ref': booking.booking_ref,
            'property_title': booking.rental_property.title,
            'guest_name': booking.guest.get_full_name() or booking.guest.email,
            'guest_email': booking.guest.email,
            'check_in': booking.check_in.strftime('%B %d, %Y'),
            'check_out': booking.check_out.strftime('%B %d, %Y'),
            'num_nights': booking.nights,
            'num_guests': booking.number_of_guests,
            'currency': booking.currency,
            'host_payout': f"{(booking.nightly_total + booking.service_fee + booking.cleaning_fee - booking.commission_fee):,.2f}",
            'booking_url': f"{settings.FRONTEND_URL}/host/bookings/{booking.id}",
            'message_url': f"{settings.FRONTEND_URL}/messages",
        }
        
        send_templated_email.delay(
            'host_new_booking',
            f'New Booking - {booking.rental_property.title}',
            [booking.rental_property.host.email],
            host_context
        )
        
        logger.info(f"Booking confirmation emails queued for {booking.booking_ref}")
    except Booking.DoesNotExist:
        logger.error(f"Booking with id {booking_id} not found")
    except Exception as e:
        logger.error(f"Error sending booking confirmation: {str(e)}")


@shared_task
def send_payment_receipt_email(payment_id):
    """Send payment receipt to guest using HTML template"""
    from apps.payments.models import Payment
    
    try:
        payment = Payment.objects.select_related(
            'booking__guest', 'booking__rental_property'
        ).get(id=payment_id)
        
        context = {
            'user_name': payment.booking.guest.first_name or payment.booking.guest.email.split('@')[0],
            'payment_ref': payment.gateway_ref,
            'booking_ref': payment.booking.booking_ref,
            'property_title': payment.booking.rental_property.title,
            'currency': payment.currency,
            'amount': f"{payment.amount:,.2f}",
            'payment_method': payment.get_provider_display(),
            'payment_date': payment.created_at.strftime('%B %d, %Y at %H:%M'),
            'booking_url': f"{settings.FRONTEND_URL}/bookings/{payment.booking.id}",
        }
        
        send_templated_email.delay(
            'payment_receipt',
            f'Payment Receipt - {payment.gateway_ref}',
            [payment.booking.guest.email],
            context
        )
        
        logger.info(f"Payment receipt email queued for {payment.gateway_ref}")
    except Payment.DoesNotExist:
        logger.error(f"Payment with id {payment_id} not found")
    except Exception as e:
        logger.error(f"Error sending payment receipt: {str(e)}")


def deliver_password_reset_email(user_id, reset_token, frontend_url=None):
    """Synchronously send the password reset email."""
    from apps.users.email_tokens import PASSWORD_RESET_LINK_TIMEOUT
    from apps.users.models import User

    user = User.objects.get(id=user_id)
    base_frontend_url = (frontend_url or settings.FRONTEND_URL).rstrip('/')
    context = {
        'user_name': user.first_name or user.email.split('@')[0],
        'user_email': user.email,
        'reset_url': f"{base_frontend_url}/reset-password/{reset_token}",
        'expiry_minutes': PASSWORD_RESET_LINK_TIMEOUT // 60,
    }
    deliver_email('password_reset', 'Reset your StayAfrica password', [user.email], context)


@shared_task(bind=True, max_retries=3)
def send_password_reset_email(self, user_id, reset_token, frontend_url=None):
    """Send password reset email using HTML template"""
    try:
        deliver_password_reset_email(user_id, reset_token, frontend_url=frontend_url)
    except Exception as exc:
        logger.error(f"Error sending password reset email to user {user_id}: {exc}")
        raise self.retry(exc=exc, countdown=60 * (2 ** self.request.retries))


def deliver_password_changed_email(user_id, method='reset'):
    """Security notice sent after a password is reset or changed."""
    from apps.users.models import User
    from django.utils import timezone

    user = User.objects.get(id=user_id)
    context = {
        'user_name': user.first_name or user.email.split('@')[0],
        'user_email': user.email,
        'changed_at': timezone.now().strftime('%d %B %Y at %H:%M UTC'),
        'method': method,
    }
    deliver_email('password_changed', 'Your StayAfrica password was changed', [user.email], context)


@shared_task(bind=True, max_retries=3)
def send_password_changed_email(self, user_id, method='reset'):
    try:
        deliver_password_changed_email(user_id, method=method)
    except Exception as exc:
        logger.error(f"Error sending password changed email to user {user_id}: {exc}")
        raise self.retry(exc=exc, countdown=60 * (2 ** self.request.retries))


@shared_task
def send_identity_verification_email(user_id, status, rejection_reason=None):
    """Send identity verification status email"""
    from apps.users.models import User
    
    try:
        user = User.objects.get(id=user_id)
        
        if status == 'approved':
            context = {
                'user_name': user.first_name or user.email.split('@')[0],
            }
            send_templated_email.delay(
                'identity_verification_approved',
                'Identity Verified! ✅',
                [user.email],
                context
            )
        elif status == 'rejected':
            context = {
                'user_name': user.first_name or user.email.split('@')[0],
                'rejection_reason': rejection_reason or 'Please contact support for more information.',
            }
            send_templated_email.delay(
                'identity_verification_rejected',
                'Verification Update',
                [user.email],
                context
            )
        
        logger.info(f"Identity verification {status} email queued for {user.email}")
    except User.DoesNotExist:
        logger.error(f"User with id {user_id} not found")
    except Exception as e:
        logger.error(f"Error sending identity verification email: {str(e)}")


@shared_task
def send_pending_emails():
    """
    Periodic task to send any pending emails
    This is a placeholder for more complex email queue logic
    """
    logger.info("Checking for pending emails...")
    # Implementation for email queue if needed
    pass
