"""
Host dashboard / listing endpoints must not issue per-property queries.
"""
from datetime import date, timedelta

import pytest
from django.core.cache import cache
from django.db import connection
from django.test.utils import CaptureQueriesContext
from rest_framework.test import APIClient


def _make_listing(property_factory, booking_factory, guest_user, host_user, *, rating, completed):
    from apps.reviews.models import Review

    prop = property_factory(host=host_user)
    for i, status in enumerate(['completed'] * completed + ['pending']):
        start = date.today() + timedelta(days=10 * (i + 1))
        booking = booking_factory(
            rental_property=prop, status=status, check_in=start, check_out=start + timedelta(days=2)
        )
        if status == 'completed':
            Review.objects.create(
                booking=booking, guest=guest_user, host=host_user, rating=rating, text='Lovely',
            )
    return prop


@pytest.mark.django_db
def test_host_properties_returns_stats_with_constant_queries(
    property_factory, booking_factory, guest_user, host_user
):
    client = APIClient()
    client.force_authenticate(host_user)
    url = '/api/v1/properties/host_properties/'

    _make_listing(property_factory, booking_factory, guest_user, host_user, rating=4, completed=2)
    with CaptureQueriesContext(connection) as one:
        res = client.get(url)
    assert res.status_code == 200, res.data

    row = res.data['results'][0]
    assert row['total_bookings'] == 3
    assert row['review_count'] == 2
    assert row['average_rating'] == 4.0
    assert row['total_earnings'] > 0

    for _ in range(3):
        _make_listing(property_factory, booking_factory, guest_user, host_user, rating=5, completed=1)
    with CaptureQueriesContext(connection) as four:
        res = client.get(url)
    assert res.data['count'] == 4
    # Four times the properties must not mean more queries.
    assert len(four.captured_queries) == len(one.captured_queries)


@pytest.mark.django_db
def test_public_list_review_stats_use_annotations(
    property_factory, booking_factory, guest_user, host_user
):
    _make_listing(property_factory, booking_factory, guest_user, host_user, rating=3, completed=1)
    cache.clear()
    client = APIClient()
    with CaptureQueriesContext(connection) as one:
        res = client.get('/api/v1/properties/')
    assert res.status_code == 200
    results = res.data['results'] if isinstance(res.data, dict) else res.data
    assert results[0]['average_rating'] == 3.0
    assert results[0]['review_count'] == 1

    for _ in range(3):
        _make_listing(property_factory, booking_factory, guest_user, host_user, rating=5, completed=1)
    cache.clear()  # the list endpoint caches responses
    with CaptureQueriesContext(connection) as four:
        res = client.get('/api/v1/properties/')
    assert (res.data['count'] if isinstance(res.data, dict) else len(res.data)) == 4
    assert len(four.captured_queries) == len(one.captured_queries)


@pytest.mark.django_db
def test_property_performance_is_one_query_and_exact(
    property_factory, booking_factory, guest_user, host_user
):
    from services.host_analytics import HostAnalyticsService

    _make_listing(property_factory, booking_factory, guest_user, host_user, rating=4, completed=2)
    _make_listing(property_factory, booking_factory, guest_user, host_user, rating=2, completed=1)

    with CaptureQueriesContext(connection) as ctx:
        rows = HostAnalyticsService.get_property_performance(host_user)
    assert len(ctx.captured_queries) == 1

    by_reviews = sorted(rows, key=lambda r: r['review_count'])
    assert [r['total_bookings'] for r in by_reviews] == [2, 3]
    assert [r['completed_bookings'] for r in by_reviews] == [1, 2]
    assert [r['average_rating'] for r in by_reviews] == [2.0, 4.0]
    assert all(r['total_earnings'] > 0 for r in rows)
