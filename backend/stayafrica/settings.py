import os
from pathlib import Path
from dotenv import load_dotenv

# Set GDAL library path for GeoDjango (only for Windows development)
# For Linux/production, these libraries should be installed system-wide
import platform
if platform.system() == 'Windows':
    # Resolve GDAL/GEOS from the installed osgeo package instead of hardcoding user paths
    try:
        import osgeo  # provided by the GDAL wheel
        _OSGEO_DIR = Path(osgeo.__file__).parent
        GDAL_LIBRARY_PATH = str(_OSGEO_DIR / 'gdal.dll')
        GEOS_LIBRARY_PATH = str(_OSGEO_DIR / 'geos_c.dll')
        # Helpful environment hints for runtime data (if present in the wheel)
        gdal_data = _OSGEO_DIR / 'data'
        proj_dir = _OSGEO_DIR / 'proj'
        if gdal_data.exists():
            os.environ.setdefault('GDAL_DATA', str(gdal_data))
        if proj_dir.exists():
            os.environ.setdefault('PROJ_LIB', str(proj_dir))
    except Exception as e:
        print(f"Warning: Could not initialize GDAL/GEOS from osgeo: {e}")

# Optional: Sentry error tracking (install sentry-sdk separately)
try:
    import sentry_sdk
    from sentry_sdk.integrations.django import DjangoIntegration
    HAS_SENTRY = True
except ImportError:
    HAS_SENTRY = False

# Load environment variables
# 1) Load from default .env if present
load_dotenv()

# Build paths
BASE_DIR = Path(__file__).resolve().parent.parent

# 2) Additionally load from .env.prod if present (without overriding existing env)
try:
    load_dotenv(dotenv_path=BASE_DIR / '.env.prod', override=False)
except Exception:
    pass

# 3) Also try to load a root .env one directory up (Compose-level .env)
try:
    load_dotenv(dotenv_path=BASE_DIR.parent / '.env', override=False)
except Exception:
    pass

# Security
SECRET_KEY = os.getenv('SECRET_KEY', 'django-insecure-dev-key-change-in-production')
DEBUG = os.getenv('DEBUG', 'False') == 'True'
ALLOWED_HOSTS = os.getenv(
    'ALLOWED_HOSTS',
    'localhost,127.0.0.1,backend,api.zimlegend.online,zimlegend.online,stayafrica.app,www.stayafrica.app,api.stayafrica.app'
).split(',')

# Application definition
INSTALLED_APPS = [
    # Unfold must be before django.contrib.admin
    'unfold',
    'unfold.contrib.filters',
    'unfold.contrib.import_export',
    
    # Django apps
    'django.contrib.admin',
    'django.contrib.auth',
    'django.contrib.contenttypes',
    'django.contrib.sessions',
    'django.contrib.messages',
    'django.contrib.staticfiles',
    'django.contrib.gis',
    'django.contrib.sites',  # Required for allauth
    
    # Third-party apps
    'rest_framework',
    'rest_framework_gis',
    'corsheaders',
    'django_filters',
    'drf_spectacular',
    'django_celery_beat',
    'django_celery_results',
    'channels',
    'import_export',
    'health_check',
    'health_check.db',
    'health_check.cache',
    'health_check.contrib.migrations',
    'health_check.contrib.celery',
    'health_check.contrib.redis',
    
    # 2FA and Social Auth
    'django_otp',
    'django_otp.plugins.otp_totp',
    'django_otp.plugins.otp_static',
    'allauth',
    'allauth.account',
    'allauth.socialaccount',
    'allauth.socialaccount.providers.google',
    'allauth.socialaccount.providers.facebook',
    'allauth.socialaccount.providers.apple',
    'dj_rest_auth',
    'dj_rest_auth.registration',
    
    # Local apps
    'apps.support',
    'apps.users',
    'apps.properties',
    'apps.bookings',
    'apps.payments',
    'apps.reviews',
    'apps.messaging',
    'apps.admin_dashboard',
    'apps.experiences',
    'apps.notifications',
    'apps.health',
]

MIDDLEWARE = [
    'django.middleware.security.SecurityMiddleware',
    'whitenoise.middleware.WhiteNoiseMiddleware',
    'django.contrib.sessions.middleware.SessionMiddleware',
    'corsheaders.middleware.CorsMiddleware',
    'django.middleware.common.CommonMiddleware',
    'django.middleware.csrf.CsrfViewMiddleware',
    'django.contrib.auth.middleware.AuthenticationMiddleware',
    'apps.users.middleware.UpdateLastSeenMiddleware',
    'django.contrib.messages.middleware.MessageMiddleware',
    'django.middleware.clickjacking.XFrameOptionsMiddleware',
    'allauth.account.middleware.AccountMiddleware',
    'utils.exception_handlers.RequestLoggingMiddleware',
    'utils.api_versioning.APIVersionMiddleware',
]

ROOT_URLCONF = 'stayafrica.urls'

TEMPLATES = [
    {
        'BACKEND': 'django.template.backends.django.DjangoTemplates',
        'DIRS': [BASE_DIR / 'templates'],
        'APP_DIRS': True,
        'OPTIONS': {
            'context_processors': [
                'django.template.context_processors.debug',
                'django.template.context_processors.request',
                'django.contrib.auth.context_processors.auth',
                'django.contrib.messages.context_processors.messages',
            ],
        },
    },
]

WSGI_APPLICATION = 'stayafrica.wsgi.application'
ASGI_APPLICATION = 'stayafrica.asgi.application'

# Database
# Use SQLite for development, PostgreSQL for production
if DEBUG:
    # Development: SQLite
    DATABASES = {
        'default': {
            'ENGINE': 'django.contrib.gis.db.backends.spatialite',
            'NAME': BASE_DIR / 'db.sqlite3',
        }
    }
    # Optional: path to SpatiaLite DLL on Windows (required for Spatialite backend)
    # Set SPATIALITE_LIBRARY_PATH env var to the full DLL path, e.g.
    # C:\OSGeo4W\bin\mod_spatialite.dll
    SPATIALITE_LIBRARY_PATH = os.getenv('SPATIALITE_LIBRARY_PATH', 'mod_spatialite')
else:
    # Production: PostgreSQL with GIS support
    DATABASES = {
        'default': {
            'ENGINE': os.getenv('DB_ENGINE', 'django.contrib.gis.db.backends.postgis'),
            'NAME': os.getenv('DB_NAME', 'stayafrica_db'),
            'USER': os.getenv('DB_USER', 'postgres'),
            'PASSWORD': os.getenv('DB_PASSWORD', 'postgres'),
            'HOST': os.getenv('DB_HOST', 'localhost'),
            'PORT': os.getenv('DB_PORT', '5432'),
            'OPTIONS': {
                # Disable SSL requirement for database connections
                'sslmode': os.getenv('DB_SSLMODE', 'disable'),
                # Connection timeout (seconds)
                'connect_timeout': 10,
                # Query timeout (milliseconds) - 30 seconds
                'options': '-c statement_timeout=30000',
            },
        }
    }

# Password validation
AUTH_PASSWORD_VALIDATORS = [
    {'NAME': 'django.contrib.auth.password_validation.UserAttributeSimilarityValidator'},
    {'NAME': 'django.contrib.auth.password_validation.MinimumLengthValidator'},
    {'NAME': 'django.contrib.auth.password_validation.CommonPasswordValidator'},
    {'NAME': 'django.contrib.auth.password_validation.NumericPasswordValidator'},
]

# Authentication Backends
AUTHENTICATION_BACKENDS = [
    # Django default
    'django.contrib.auth.backends.ModelBackend',
    # Allauth social authentication
    'allauth.account.auth_backends.AuthenticationBackend',
]

# Internationalization
LANGUAGE_CODE = 'en-us'
TIME_ZONE = 'UTC'
USE_I18N = True
USE_TZ = True

# Static files
STATIC_URL = '/static/'
STATIC_ROOT = BASE_DIR / 'staticfiles'
STATICFILES_DIRS = [BASE_DIR / 'static']

# Media files
MEDIA_URL = '/media/'
MEDIA_ROOT = BASE_DIR / 'media'

# AWS S3 Configuration (Optional: install django-storages and boto3 separately)
USE_S3 = os.getenv('USE_S3', 'False') == 'True'
if USE_S3:
    try:
        AWS_ACCESS_KEY_ID = os.getenv('AWS_ACCESS_KEY_ID')
        AWS_SECRET_ACCESS_KEY = os.getenv('AWS_SECRET_ACCESS_KEY')
        AWS_STORAGE_BUCKET_NAME = os.getenv('AWS_STORAGE_BUCKET_NAME')
        AWS_S3_REGION_NAME = os.getenv('AWS_S3_REGION_NAME', 'us-east-1')
        AWS_S3_CUSTOM_DOMAIN = f'{AWS_STORAGE_BUCKET_NAME}.s3.amazonaws.com'
        STATIC_URL = f'https://{AWS_S3_CUSTOM_DOMAIN}/static/'
        MEDIA_URL = f'https://{AWS_S3_CUSTOM_DOMAIN}/media/'
        STORAGES = {
            'default': 'storages.backends.s3boto3.S3Boto3Storage',
            'staticfiles': 'storages.backends.s3boto3.S3StaticStorage',
        }
    except Exception as e:
        print(f'Warning: S3 configuration error. Using local storage. Error: {e}')

# Custom User Model
AUTH_USER_MODEL = 'users.User'

# DRF Configuration
REST_FRAMEWORK = {
    'DEFAULT_AUTHENTICATION_CLASSES': (
        'apps.users.authentication.VersionedJWTAuthentication',
    ),
    'DEFAULT_PERMISSION_CLASSES': (
        'rest_framework.permissions.IsAuthenticated',
    ),
    'DEFAULT_FILTER_BACKENDS': (
        'django_filters.rest_framework.DjangoFilterBackend',
        'rest_framework.filters.SearchFilter',
        'rest_framework.filters.OrderingFilter',
    ),
    'DEFAULT_SCHEMA_CLASS': 'drf_spectacular.openapi.AutoSchema',
    'DEFAULT_PAGINATION_CLASS': 'rest_framework.pagination.PageNumberPagination',
    'PAGE_SIZE': 20,
    'DEFAULT_THROTTLE_CLASSES': [
        'rest_framework.throttling.AnonRateThrottle',
        'rest_framework.throttling.UserRateThrottle',
    ],
    'DEFAULT_THROTTLE_RATES': {
        'anon': '500/hour',   # Anonymous users: 500 requests per hour
        'user': '2000/hour',  # Authenticated users: 2000 requests per hour
        'login': '10/minute', # Login throttle — prevents brute force while being reasonable
    },
    'EXCEPTION_HANDLER': 'utils.exception_handlers.custom_exception_handler',
}

# JWT Configuration
from datetime import timedelta
SIMPLE_JWT = {
    'ACCESS_TOKEN_LIFETIME': timedelta(hours=int(os.getenv('JWT_EXPIRATION_HOURS', '24'))),
    'REFRESH_TOKEN_LIFETIME': timedelta(days=int(os.getenv('JWT_REFRESH_EXPIRATION_DAYS', '7'))),
    'ALGORITHM': os.getenv('JWT_ALGORITHM', 'HS256'),
    'SIGNING_KEY': os.getenv('JWT_SECRET_KEY', SECRET_KEY),
    'ROTATE_REFRESH_TOKENS': True,
    'BLACKLIST_AFTER_ROTATION': True,
    'UPDATE_LAST_LOGIN': True,
}

# CORS Configuration
CORS_ALLOWED_ORIGINS = [
    'http://localhost:3000',
    'http://localhost:3001',
    'http://127.0.0.1:3000',
    'http://backend:8000',
    'https://zimlegend.online',
    'https://api.zimlegend.online',
    'https://stayafrica.app',
    'https://www.stayafrica.app',
    'https://api.stayafrica.app',
]

# Allow sending of credentials/authorization from browser
CORS_ALLOW_CREDENTIALS = True

# Be explicit about allowed methods and headers to ensure preflight success
CORS_ALLOW_METHODS = [
    'GET',
    'POST',
    'PUT',
    'PATCH',
    'DELETE',
    'OPTIONS',
]

CORS_ALLOW_HEADERS = [
    'accept',
    'accept-encoding',
    'authorization',
    'content-type',
    'origin',
    'user-agent',
    'x-csrftoken',
    'x-requested-with',
]

# CSRF trusted origins must include the full scheme + domain.
CSRF_TRUSTED_ORIGINS = os.getenv(
    'CSRF_TRUSTED_ORIGINS',
    'https://api.zimlegend.online,https://zimlegend.online,https://stayafrica.app,https://www.stayafrica.app,https://api.stayafrica.app,http://backend:8000'
).split(',')

# Ensure Django recognizes HTTPS forwarded by Nginx Proxy Manager
USE_X_FORWARDED_HOST = True
SECURE_PROXY_SSL_HEADER = ('HTTP_X_FORWARDED_PROTO', 'https')

# Secure cookies in production
SESSION_COOKIE_SECURE = not DEBUG
CSRF_COOKIE_SECURE = not DEBUG
SESSION_COOKIE_SAMESITE = 'Lax'
CSRF_COOKIE_SAMESITE = 'Lax'

# Production security settings
if not DEBUG:
    SECURE_HSTS_SECONDS = 31536000  # 1 year
    SECURE_HSTS_INCLUDE_SUBDOMAINS = True
    SECURE_HSTS_PRELOAD = True
    SECURE_SSL_REDIRECT = bool(os.getenv('SECURE_SSL_REDIRECT', 'True') == 'True')
    # Exempt internal-only paths from SSL redirect (Prometheus scrapes backend directly over HTTP)
    SECURE_REDIRECT_EXEMPT = [r'^metrics/']
    SECURE_BROWSER_XSS_FILTER = True
    SECURE_CONTENT_TYPE_NOSNIFF = True
    X_FRAME_OPTIONS = 'DENY'
    SESSION_COOKIE_HTTPONLY = True
    CSRF_COOKIE_HTTPONLY = True
    SESSION_COOKIE_AGE = 86400  # 24 hours

# Celery Configuration
CELERY_BROKER_URL = os.getenv('CELERY_BROKER_URL', 'redis://localhost:6379/0')
CELERY_RESULT_BACKEND = os.getenv('CELERY_RESULT_BACKEND', 'redis://localhost:6379/0')
CELERY_ACCEPT_CONTENT = ['json']
CELERY_TASK_SERIALIZER = 'json'
CELERY_RESULT_SERIALIZER = 'json'
CELERY_TIMEZONE = 'UTC'
CELERY_TASK_TRACK_STARTED = True
CELERY_TASK_TIME_LIMIT = 30 * 60  # 30 minutes
CELERY_BEAT_SCHEDULER = 'django_celery_beat.schedulers:DatabaseScheduler'

# Explicit task module imports — autodiscover_tasks doesn't reliably find
# modules in the top-level tasks/ package (it's designed for Django apps).
CELERY_IMPORTS = [
    'tasks.email_tasks',
    'tasks.payment_tasks',
    'tasks.notification_tasks',
    'tasks.booking_expiration_tasks',
    'tasks.image_tasks',
    'tasks.geocoding_tasks',
    'tasks.analytics_tasks',
]

from kombu import Queue
from celery.schedules import crontab

# Queue definitions — 3 priority levels
CELERY_TASK_QUEUES = [
    Queue('high_priority'),   # emails, payments, notifications — latency-sensitive
    Queue('default'),         # general tasks
    Queue('analytics'),       # heavy batch processing — can tolerate delay
]
CELERY_TASK_DEFAULT_QUEUE = 'default'

# Route tasks to queues by module
CELERY_TASK_ROUTES = {
    # High priority — user-facing, latency-sensitive
    'tasks.email_tasks.*': {'queue': 'high_priority'},
    'tasks.payment_tasks.*': {'queue': 'high_priority'},
    'tasks.notification_tasks.*': {'queue': 'high_priority'},
    'tasks.booking_expiration_tasks.*': {'queue': 'high_priority'},
    # Analytics — heavy batch, can run slower
    'tasks.analytics_tasks.*': {'queue': 'analytics'},
    # Housekeeping — low priority batch
    'tasks.image_tasks.*': {'queue': 'analytics'},
    'tasks.geocoding_tasks.*': {'queue': 'analytics'},
}

# Celery Beat Configuration
CELERY_BEAT_SCHEDULE = {
    # ── Real-time tasks (every 1–5 minutes) ──────────────────────
    'send-pending-emails': {
        'task': 'tasks.email_tasks.send_pending_emails',
        'schedule': timedelta(minutes=1),    # every 1 min
        'options': {'queue': 'high_priority'},
    },
    'expire-stale-payments': {
        'task': 'tasks.payment_tasks.expire_stale_payments',
        'schedule': timedelta(minutes=5),    # every 5 min
        'options': {'queue': 'high_priority'},
    },
    'process-scheduled-messages': {
        'task': 'tasks.notification_tasks.process_scheduled_messages',
        'schedule': timedelta(minutes=2),    # every 2 min
        'options': {'queue': 'high_priority'},
    },

    # ── Frequent operational tasks (every 10–30 minutes) ─────────
    'auto-host-payouts': {
        'task': 'tasks.payment_tasks.process_host_payouts',
        'schedule': timedelta(minutes=10),   # every 10 min
        'options': {'queue': 'high_priority'},
    },
    'refresh-admin-stats': {
        'task': 'tasks.payment_tasks.refresh_admin_stats',
        'schedule': timedelta(minutes=15),   # every 15 min
        'options': {'queue': 'analytics'},
    },
    'daily-notifications': {
        'task': 'tasks.notification_tasks.send_daily_notifications',
        'schedule': timedelta(minutes=2),    # every 2 min — near-instant
        'options': {'queue': 'high_priority'},
    },

    # ── Booking Expiration (every 15 minutes) ────────────────────
    'expire-pending-bookings': {
        'task': 'tasks.booking_expiration_tasks.expire_pending_bookings',
        'schedule': timedelta(minutes=15),
        'options': {'queue': 'high_priority'},
    },
    'send-pending-reminders': {
        'task': 'tasks.booking_expiration_tasks.send_pending_booking_reminders',
        'schedule': timedelta(minutes=15),
        'options': {'queue': 'high_priority'},
    },

    # ── Analytics (every 1–2 hours — idempotent, safe to repeat) ─
    'property-analytics': {
        'task': 'tasks.analytics_tasks.compute_daily_property_analytics',
        'schedule': timedelta(hours=1),      # every 1 hr
        'options': {'queue': 'analytics'},
    },
    'message-analytics': {
        'task': 'tasks.analytics_tasks.compute_message_analytics',
        'schedule': timedelta(hours=1),      # every 1 hr
        'options': {'queue': 'analytics'},
    },
    'host-summaries': {
        'task': 'tasks.analytics_tasks.generate_host_summaries',
        'schedule': timedelta(hours=2),      # every 2 hrs
        'options': {'queue': 'analytics'},
    },
    'revenue-projections': {
        'task': 'tasks.analytics_tasks.generate_revenue_projections',
        'schedule': timedelta(hours=6),      # every 6 hrs
        'options': {'queue': 'analytics'},
    },
    'performance-benchmarks': {
        'task': 'tasks.analytics_tasks.compute_performance_benchmarks',
        'schedule': timedelta(hours=6),      # every 6 hrs
        'options': {'queue': 'analytics'},
    },

    # ── Housekeeping (every 1–4 hours) ───────────────────────────
    'cleanup-old-images': {
        'task': 'tasks.image_tasks.cleanup_old_images',
        'schedule': timedelta(hours=4),      # every 4 hrs
        'options': {'queue': 'analytics'},
    },
    'refresh-property-geocodes': {
        'task': 'tasks.geocoding_tasks.refresh_property_geocodes',
        'schedule': timedelta(hours=4),      # every 4 hrs
        'options': {'queue': 'analytics'},
    },
    'refresh-property-pois': {
        'task': 'tasks.analytics_tasks.refresh_property_pois',
        'schedule': timedelta(hours=1),      # every 1 hr
        'options': {'queue': 'analytics'},
    },

    # ── Booking lifecycle automation ──────────────────────────────
    'auto-complete-bookings': {
        'task': 'tasks.notification_tasks.auto_complete_bookings',
        'schedule': timedelta(hours=6),      # every 6 hrs
        'options': {'queue': 'default'},
    },
}

# Sentry Configuration (Optional)
SENTRY_DSN = os.getenv('SENTRY_DSN')
if SENTRY_DSN and HAS_SENTRY:
    try:
        sentry_sdk.init(
            dsn=SENTRY_DSN,
            integrations=[DjangoIntegration()],
            traces_sample_rate=0.1,
            send_default_pii=False,
        )
    except Exception as e:
        print(f'Warning: Sentry initialization failed. Error: {e}')

# ImageKit Configuration (Optional: install pillow and django-imagekit separately)
try:
    IMAGEKIT_DEFAULT_CACHEFILE_DIR = 'CACHE/images'
    IMAGEKIT_SPEC_CACHEFILE_DIR = 'CACHE/images/%s/%s'
    IMAGEKIT_PILLOW_DEFAULT_OPTIONS = {'quality': 92}
except Exception as e:
    print(f'Warning: ImageKit not available. Install pillow and django-imagekit. Error: {e}')

# Application Settings
COMMISSION_RATE = float(os.getenv('COMMISSION_RATE', '0.07'))
SERVICE_FEE = float(os.getenv('SERVICE_FEE', '3.00'))
DEFAULT_CURRENCY = os.getenv('DEFAULT_CURRENCY', 'USD')

# Email Configuration
# Works with any external SMTP provider: Hostinger, Mailbaby, Gmail, AWS SES,
# SendGrid, Mailgun, Zoho, etc. Just set the env vars below.
#
# Common provider settings:
#   Hostinger:  EMAIL_HOST=smtp.hostinger.com  PORT=465  USE_SSL=True   USE_TLS=False
#   Mailbaby:   EMAIL_HOST=smtp.mail.baby      PORT=587  USE_SSL=False  USE_TLS=True
#   Gmail:      EMAIL_HOST=smtp.gmail.com      PORT=587  USE_SSL=False  USE_TLS=True
#   AWS SES:    EMAIL_HOST=email-smtp.us-east-1.amazonaws.com  PORT=587  USE_TLS=True
#   SendGrid:   EMAIL_HOST=smtp.sendgrid.net   PORT=587  USE_SSL=False  USE_TLS=True
#   Mailgun:    EMAIL_HOST=smtp.mailgun.org    PORT=587  USE_SSL=False  USE_TLS=True
#   Zoho:       EMAIL_HOST=smtp.zoho.com       PORT=465  USE_SSL=True   USE_TLS=False
EMAIL_BACKEND = os.getenv('EMAIL_BACKEND', 'django.core.mail.backends.console.EmailBackend')
EMAIL_HOST = os.getenv('EMAIL_HOST', 'localhost')
EMAIL_PORT = int(os.getenv('EMAIL_PORT', '587'))
EMAIL_USE_TLS = os.getenv('EMAIL_USE_TLS', 'True') == 'True'
EMAIL_USE_SSL = os.getenv('EMAIL_USE_SSL', 'False') == 'True'
EMAIL_HOST_USER = os.getenv('EMAIL_HOST_USER', '')
EMAIL_HOST_PASSWORD = os.getenv('EMAIL_HOST_PASSWORD', '')
DEFAULT_FROM_EMAIL = os.getenv('DEFAULT_FROM_EMAIL', 'StayAfrica <noreply@stayafrica.app>')
EMAIL_TIMEOUT = int(os.getenv('EMAIL_TIMEOUT', '30'))

# Firebase Cloud Messaging (Push Notifications)
# Download the service account JSON from Firebase Console → Project Settings → Service Accounts
# Store it at backend/firebase-credentials.json (gitignored) or set the env var to the path
FIREBASE_CREDENTIALS_PATH = os.getenv('FIREBASE_CREDENTIALS_PATH', os.path.join(BASE_DIR, 'firebase-credentials.json'))

# Frontend URL for emails
FRONTEND_URL = os.getenv('FRONTEND_URL', 'https://stayafrica.app')

# Extra origins (comma-separated) that may receive auth links in emails, on top
# of FRONTEND_URL and CORS_ALLOWED_ORIGINS. Any other request Origin falls back
# to FRONTEND_URL so reset/verification tokens can't be sent to foreign hosts.
EMAIL_LINK_ALLOWED_ORIGINS = [o.strip() for o in os.getenv('EMAIL_LINK_ALLOWED_ORIGINS', '').split(',') if o.strip()]
# Where email images (logo) are loaded from; must be publicly reachable.
EMAIL_ASSET_URL = os.getenv('EMAIL_ASSET_URL', FRONTEND_URL)
SUPPORT_EMAIL = os.getenv('SUPPORT_EMAIL', 'support@stayafrica.app')
# Token lifetimes for auth emails (seconds).
EMAIL_VERIFICATION_TIMEOUT = int(os.getenv('EMAIL_VERIFICATION_TIMEOUT', str(60 * 60 * 24)))
PASSWORD_RESET_LINK_TIMEOUT = int(os.getenv('PASSWORD_RESET_LINK_TIMEOUT', str(60 * 60)))
# How auth emails are sent: 'thread' (default, no Celery dependency),
# 'celery' (queue only) or 'sync' (inline; used by tests).
AUTH_EMAIL_DELIVERY = os.getenv('AUTH_EMAIL_DELIVERY', 'thread')

# Site URL used for payment gateway redirect URLs (Stripe checkout, Paynow, etc.)
# This should be the FRONTEND URL – users are redirected here after payment.
SITE_URL = os.getenv('SITE_URL', FRONTEND_URL)

# Backend URL for server-to-server webhook notifications (Paynow result_url, etc.)
BACKEND_URL = os.getenv('BACKEND_URL', 'https://api.stayafrica.app')

# Create logs directory if it doesn't exist
import os as log_os
log_os.makedirs(BASE_DIR / 'logs', exist_ok=True)

# Logging
LOGGING = {
    'version': 1,
    'disable_existing_loggers': False,
    'formatters': {
        'verbose': {
            'format': '{levelname} {asctime} {module} {process:d} {thread:d} {message}',
            'style': '{',
        },
        'simple': {
            'format': '{levelname} {asctime} {message}',
            'style': '{',
        },
    },
    'handlers': {
        'console': {
            'class': 'logging.StreamHandler',
            'formatter': 'verbose',
        },
        'file': {
            'class': 'logging.handlers.RotatingFileHandler',
            'filename': BASE_DIR / 'logs/stayafrica.log',
            'formatter': 'simple',
            'maxBytes': 1024 * 1024 * 10,  # 10MB
            'backupCount': 5,
        },
    },
    'root': {
        'handlers': ['console', 'file'],
        'level': 'INFO',
    },
    'loggers': {
        'django': {
            'handlers': ['console', 'file'],
            'level': 'INFO',
            'propagate': False,
        },
        'apps': {
            'handlers': ['console', 'file'],
            'level': 'INFO',
            'propagate': False,
        },
        'services': {
            'handlers': ['console', 'file'],
            'level': 'INFO',
            'propagate': False,
        },
        'tasks': {
            'handlers': ['console', 'file'],
            'level': 'INFO',
            'propagate': False,
        },
    },
}

# Cache Configuration
# Using Redis for both development and production
REDIS_URL = os.getenv('REDIS_URL', 'redis://localhost:6379')

# If REDIS_URL already includes a DB suffix (e.g. redis://host:6379/0),
# strip it before appending cache DB indexes to avoid invalid URLs like /0/1.
_redis_url_clean = REDIS_URL.rstrip('/')
_redis_last_segment = _redis_url_clean.rsplit('/', 1)[-1]
if _redis_last_segment.isdigit():
    REDIS_CACHE_BASE_URL = _redis_url_clean.rsplit('/', 1)[0]
else:
    REDIS_CACHE_BASE_URL = _redis_url_clean

CACHES = {
    'default': {
        'BACKEND': 'django_redis.cache.RedisCache',
        'LOCATION': f'{REDIS_CACHE_BASE_URL}/1',  # DB 1 for general cache
        'OPTIONS': {
            'CLIENT_CLASS': 'django_redis.client.DefaultClient',
            'CONNECTION_POOL_KWARGS': {'max_connections': 50},
            'COMPRESSOR': 'django_redis.compressors.zlib.ZlibCompressor',
            'IGNORE_EXCEPTIONS': True,  # Don't crash if Redis is down
        },
        'KEY_PREFIX': 'stayafrica',
        'TIMEOUT': 300,  # 5 minutes default
    },
    # Separate cache for sessions (faster, no compression)
    'session': {
        'BACKEND': 'django_redis.cache.RedisCache',
        'LOCATION': f'{REDIS_CACHE_BASE_URL}/2',  # DB 2 for sessions
        'OPTIONS': {
            'CLIENT_CLASS': 'django_redis.client.DefaultClient',
            'CONNECTION_POOL_KWARGS': {'max_connections': 50},
        },
        'KEY_PREFIX': 'session',
        'TIMEOUT': 86400,  # 24 hours
    },
    # Cache for rate limiting
    'ratelimit': {
        'BACKEND': 'django_redis.cache.RedisCache',
        'LOCATION': f'{REDIS_CACHE_BASE_URL}/3',  # DB 3 for rate limits
        'OPTIONS': {
            'CLIENT_CLASS': 'django_redis.client.DefaultClient',
        },
        'KEY_PREFIX': 'rl',
        'TIMEOUT': 60,  # 1 minute
    },
}

# Use Redis for session storage (faster than database)
SESSION_ENGINE = 'django.contrib.sessions.backends.cache'

# Health Check Configuration
HEALTH_CHECK = {
    'DISK_USAGE_MAX': 90,  # percent
    'MEMORY_MIN': 100,     # MB
}
SESSION_CACHE_ALIAS = 'session'

# Channels Layer Configuration (WebSockets)
# Configuration for real-time message passing between server instances
CHANNELS_CAPACITY = int(os.getenv('CHANNELS_CAPACITY', '1500'))  # Maximum messages per channel
CHANNELS_EXPIRY = int(os.getenv('CHANNELS_EXPIRY', '10'))  # Message expiry in seconds
CHANNELS_ENCRYPTION_KEY = os.getenv('CHANNELS_ENCRYPTION_KEY', None)

# Uses Redis for real-time message passing between server instances
if DEBUG:
    # Development: Use Redis with basic configuration
    CHANNEL_LAYERS = {
        'default': {
            'BACKEND': 'channels_redis.core.RedisChannelLayer',
            'CONFIG': {
                'hosts': [REDIS_URL],
                'capacity': CHANNELS_CAPACITY,
                'expiry': CHANNELS_EXPIRY,
            },
        },
    }
else:
    # Production: Use Redis with optional encryption for message security
    channel_config = {
        'hosts': [REDIS_URL],
        'capacity': CHANNELS_CAPACITY,
        'expiry': CHANNELS_EXPIRY,
    }
    # Add encryption if CHANNELS_ENCRYPTION_KEY is configured (recommended for production)
    if CHANNELS_ENCRYPTION_KEY:
        channel_config['symmetric_encryption_keys'] = [CHANNELS_ENCRYPTION_KEY]
    
    CHANNEL_LAYERS = {
        'default': {
            'BACKEND': 'channels_redis.core.RedisChannelLayer',
            'CONFIG': channel_config,
        },
    }

# Erlang Messaging Service Configuration
ERLANG_MESSAGING_URL = os.getenv('ERLANG_MESSAGING_URL', 'http://erlang-messaging:8765')
ERLANG_SHARED_SECRET = os.getenv('ERLANG_SHARED_SECRET', None)

# Rate Limiting
RATELIMIT_ENABLE = os.getenv('RATELIMIT_ENABLE', 'True') == 'True'
RATELIMIT_USE_CACHE = 'default'

# Default primary key field type
DEFAULT_AUTO_FIELD = 'django.db.models.BigAutoField'

# Django Unfold Configuration - StayAfrica Brand Colors (v0.81.0 format)
UNFOLD = {
    "SITE_TITLE": "StayAfrica Admin",
    "SITE_HEADER": "StayAfrica Administration",
    "SITE_URL": "/",
    # SITE_ICON: small icon shown in sidebar header (callable returning URL)
    "SITE_ICON": {
        "light": lambda request: f"{STATIC_URL}logo.png",
        "dark": lambda request: f"{STATIC_URL}logo.png",
    },
    # SITE_LOGO: larger logo (optional, shown on login / sidebar)
    "SITE_LOGO": {
        "light": lambda request: f"{STATIC_URL}logo.png",
        "dark": lambda request: f"{STATIC_URL}logo.png",
    },
    "SITE_SYMBOL": "travel_explore",  # Material Symbols icon name
    "SHOW_HISTORY": True,
    "SHOW_VIEW_ON_SITE": True,
    "ENVIRONMENT": "stayafrica.settings.environment_callback",
    "DASHBOARD_CALLBACK": "stayafrica.settings.dashboard_callback",
    "LOGIN": {
        "redirect_after": lambda request: "/admin/",
    },
    "STYLES": [
        f"{STATIC_URL}admin/css/custom.css",
    ],
    "BORDER_RADIUS": "6px",
    "COLORS": {
        "base": {
            "50": "244 241 234",    # Ivory Sand lightest
            "100": "237 232 222",
            "200": "218 210 194",
            "300": "189 179 159",
            "400": "143 133 114",
            "500": "107 98 82",
            "600": "82 74 61",
            "700": "58 55 47",
            "800": "36 34 29",
            "900": "18 17 15",
            "950": "10 9 8",
        },
        "primary": {
            "50": "240 247 244",    # Very light moss
            "100": "220 237 229",   # Light moss
            "200": "178 213 196",   # Lighter moss
            "300": "128 182 157",   # Medium-light moss
            "400": "84 148 118",    # Medium moss
            "500": "58 92 80",      # Moss Green #3A5C50 (brand primary)
            "600": "46 73 64",      # Dark Moss Green
            "700": "29 57 47",      # Darker Moss Green
            "800": "18 47 38",      # Deep Forest #122F26
            "900": "10 26 21",      # Savanna Text #0A1A15
            "950": "5 13 11",       # Almost Black
        },
        "font": {
            "subtle-light": "var(--color-base-500)",
            "subtle-dark": "var(--color-base-400)",
            "default-light": "var(--color-base-700)",
            "default-dark": "var(--color-base-300)",
            "important-light": "var(--color-base-900)",
            "important-dark": "var(--color-base-100)",
        },
    },
    "THEME": "light",
    "EXTENSIONS": {
        "modeltranslation": {
            "flags": {
                "en": "\U0001F1EC\U0001F1E7",
                "fr": "\U0001F1EB\U0001F1F7",
                "sw": "\U0001F1F9\U0001F1FF",
            },
        },
    },
    "SITE_FAVICONS": [
        {
            "rel": "icon",
            "sizes": "32x32",
            "type": "image/x-icon",
            "href": lambda request: f"{STATIC_URL}favicon.ico",
        },
        {
            "rel": "icon",
            "sizes": "32x32",
            "type": "image/png",
            "href": lambda request: f"{STATIC_URL}favicon.png",
        },
    ],
    "SIDEBAR": {
        "show_search": True,
        "show_all_applications": True,
        "navigation": [
            {
                "title": "Dashboard",
                "separator": False,
                "items": [
                    {
                        "title": "Overview",
                        "icon": "dashboard",
                        "link": "/admin/",
                    },
                ],
            },
            {
                "title": "User Management",
                "separator": True,
                "collapsible": True,
                "items": [
                    {
                        "title": "Users",
                        "icon": "people",
                        "link": "/admin/users/user/",
                    },
                ],
            },
            {
                "title": "Property Management",
                "separator": True,
                "collapsible": True,
                "items": [
                    {
                        "title": "Properties",
                        "icon": "home",
                        "link": "/admin/properties/property/",
                    },
                    {
                        "title": "Amenities",
                        "icon": "star",
                        "link": "/admin/properties/amenity/",
                    },
                    {
                        "title": "Property Images",
                        "icon": "photo_library",
                        "link": "/admin/properties/propertyimage/",
                    },
                ],
            },
            {
                "title": "Bookings & Payments",
                "separator": True,
                "collapsible": True,
                "items": [
                    {
                        "title": "Bookings",
                        "icon": "calendar_today",
                        "link": "/admin/bookings/booking/",
                    },
                    {
                        "title": "Payments",
                        "icon": "payments",
                        "link": "/admin/payments/payment/",
                    },
                ],
            },
            {
                "title": "Communication",
                "separator": True,
                "collapsible": True,
                "items": [
                    {
                        "title": "Messages",
                        "icon": "mail",
                        "link": "/admin/messaging/message/",
                    },
                    {
                        "title": "Reviews",
                        "icon": "rate_review",
                        "link": "/admin/reviews/review/",
                    },
                ],
            },
            {
                "title": "System",
                "separator": True,
                "collapsible": True,
                "items": [
                    {
                        "title": "Configuration",
                        "icon": "settings",
                        "link": "/admin/admin_dashboard/systemconfiguration/",
                    },
                    {
                        "title": "Audit Logs",
                        "icon": "history",
                        "link": "/admin/admin_dashboard/auditlog/",
                    },
                    {
                        "title": "Statistics",
                        "icon": "analytics",
                        "link": "/admin/admin_dashboard/adminstats/",
                    },
                ],
            },
        ],
    },
    "TABS": [
        {
            "models": [
                {"name": "users.user", "detail": True},
            ],
            "items": [
                {
                    "title": "User Details",
                    "link": "/admin/users/user/{id}/change/",
                    "permission": lambda request: True,
                },
                {
                    "title": "Bookings",
                    "link": "/admin/bookings/booking/?guest__id__exact={id}",
                    "permission": lambda request: True,
                },
                {
                    "title": "Reviews",
                    "link": "/admin/reviews/review/?guest__id__exact={id}",
                    "permission": lambda request: True,
                },
            ],
        },
        {
            "models": [
                {"name": "properties.property", "detail": True},
            ],
            "items": [
                {
                    "title": "Property Details",
                    "link": "/admin/properties/property/{id}/change/",
                    "permission": lambda request: True,
                },
                {
                    "title": "Images",
                    "link": "/admin/properties/propertyimage/?property__id__exact={id}",
                    "permission": lambda request: True,
                },
                {
                    "title": "Bookings",
                    "link": "/admin/bookings/booking/?rental_property__id__exact={id}",
                    "permission": lambda request: True,
                },
            ],
        },
    ],
}


def environment_callback(request):
    """
    Display environment badge in admin header
    Callback for UNFOLD configuration
    """
    from django.conf import settings
    if settings.DEBUG:
        return ["Development", "warning"]  # warning = amber color
    return ["Production", "success"]  # success = green color


def dashboard_callback(request, context):
    """
    Add custom data to the dashboard context
    Callback for UNFOLD configuration
    """
    # Add navigation link to view website
    context.update({
        "navigation": [
            {"title": "View Website", "link": "/", "icon": "open_in_new"},
        ],
    })
    return context


# ============================================================================
# SOCIAL AUTHENTICATION CONFIGURATION
# ============================================================================

# Django Allauth Configuration
ACCOUNT_EMAIL_REQUIRED = True
ACCOUNT_USERNAME_REQUIRED = False
ACCOUNT_AUTHENTICATION_METHOD = 'email'
ACCOUNT_EMAIL_VERIFICATION = 'optional'  # Change to 'mandatory' for production
ACCOUNT_UNIQUE_EMAIL = True
ACCOUNT_USER_MODEL_USERNAME_FIELD = 'username'
ACCOUNT_USER_MODEL_EMAIL_FIELD = 'email'

# Social Account Configuration
SOCIALACCOUNT_AUTO_SIGNUP = True
SOCIALACCOUNT_EMAIL_VERIFICATION = 'none'  # Handled by providers
SOCIALACCOUNT_QUERY_EMAIL = True

# Provider-specific settings
# NOTE: OAuth client IDs/secrets are stored in the database via allauth's SocialApp model.
# Manage them via Django Admin at /admin/socialaccount/socialapp/
# Only scope/behaviour config goes here — no hardcoded credentials.
SOCIALACCOUNT_PROVIDERS = {
    'google': {
        'SCOPE': [
            'profile',
            'email',
        ],
        'AUTH_PARAMS': {
            'access_type': 'online',
        },
    },
    'facebook': {
        'METHOD': 'oauth2',
        'SCOPE': ['email', 'public_profile'],
        'AUTH_PARAMS': {'auth_type': 'reauthenticate'},
        'FIELDS': [
            'id',
            'email',
            'name',
            'first_name',
            'last_name',
            'verified',
            'locale',
            'timezone',
            'link',
            'gender',
            'updated_time',
        ],
        'EXCHANGE_TOKEN': True,
        'VERIFIED_EMAIL': False,
        'VERSION': 'v21.0',
    },
    'apple': {},
}

# REST Auth Configuration
REST_AUTH = {
    'USE_JWT': True,
    'JWT_AUTH_COOKIE': 'stayafrica-auth',
    'JWT_AUTH_REFRESH_COOKIE': 'stayafrica-refresh-token',
    'JWT_AUTH_HTTPONLY': True,
    'USER_DETAILS_SERIALIZER': 'apps.users.serializers.UserSerializer',
    'TOKEN_MODEL': None,
}

# Site ID for django.contrib.sites (required by allauth)
SITE_ID = 1

