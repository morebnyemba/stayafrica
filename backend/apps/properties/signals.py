from django.core.cache import cache
from django.db.models.signals import post_save, post_delete
from django.dispatch import receiver
from apps.properties.models import Property

CACHE_KEY_PREFIX = 'property_list'


@receiver([post_save, post_delete], sender=Property)
def clear_property_list_cache(**kwargs):
    # delete_pattern only exists on django-redis; other backends (local dev,
    # tests) must not make every property save crash.
    delete_pattern = getattr(cache, 'delete_pattern', None)
    if delete_pattern is not None:
        delete_pattern(f"{CACHE_KEY_PREFIX}*")
