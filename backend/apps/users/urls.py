"""
Deprecated: all user/auth routes live in ``apps/users/api_urls.py``, which is
what ``stayafrica/urls.py`` mounts under ``/api/v1/``. This module re-exports
them so any old ``include('apps.users.urls')`` keeps working.
"""
from apps.users.api_urls import app_name, urlpatterns  # noqa: F401
