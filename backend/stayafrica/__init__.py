# Load the configured Celery app whenever Django starts, so that
# `.delay()` calls made from the API (gunicorn) use our broker settings and
# CELERY_TASK_ROUTES. Without this, tasks queued by the API went to Celery's
# default "celery" queue, which no worker consumes, and were silently lost
# (verification emails, booking confirmations, notifications, ...).
from .celery import app as celery_app

__all__ = ('celery_app',)
