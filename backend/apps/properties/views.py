from rest_framework import viewsets, status, filters
from rest_framework.decorators import action
from rest_framework.response import Response
from rest_framework.permissions import IsAuthenticated, AllowAny, BasePermission
from rest_framework.views import APIView
from django_filters.rest_framework import DjangoFilterBackend
from django.contrib.gis.db.models.functions import Distance
from django.contrib.gis.geos import Point
from django.db import IntegrityError, transaction
from django.db.models import Q
from django.core.exceptions import ValidationError
from django.utils.decorators import method_decorator
from django.views.decorators.cache import cache_page
from django.views.decorators.vary import vary_on_headers
from apps.properties.models import Property, Amenity, PropertyImage, SavedProperty
from apps.properties.serializers import (
    PropertySerializer,
    PropertyDetailSerializer,
    PropertyListSerializer,
    AmenitySerializer,
    SavedPropertySerializer,
    PropertyImageSerializer,
    HostPropertyListSerializer,
)
from apps.properties.validators import validate_image_file
from apps.reviews.models import Review
from apps.reviews.serializers import ReviewSerializer
from apps.bookings.models import Booking
from services.geocoding_service import GeocodingService
from services.host_analytics import HostAnalyticsService
import logging

logger = logging.getLogger(__name__)
MAX_PROPERTY_IMAGES = 20


class IsHostOrReadOnly(BasePermission):
    """
    Permission to allow hosts to create/edit/delete properties.
    Everyone can read.
    """
    def has_permission(self, request, view):
        # Allow GET requests to anyone
        if request.method in ['GET', 'HEAD', 'OPTIONS']:
            return True
        # Only authenticated users can create, update, delete
        return request.user and request.user.is_authenticated
    
    def has_object_permission(self, request, view, obj):
        # Allow GET requests to anyone
        if request.method in ['GET', 'HEAD', 'OPTIONS']:
            return True
        # Only the property host can modify
        return obj.host == request.user

from rest_framework.permissions import SAFE_METHODS

from utils.permissions import IsAdminUserOrReadOnly

class AmenityViewSet(viewsets.ModelViewSet):
    queryset = Amenity.objects.all()
    serializer_class = AmenitySerializer
    permission_classes = [IsAdminUserOrReadOnly]

class PropertyImageViewSet(viewsets.ModelViewSet):
    """
    ViewSet for global management of Property Images by admins.
    """
    queryset = PropertyImage.objects.select_related('property').all()
    serializer_class = PropertyImageSerializer
    permission_classes = [IsAdminUserOrReadOnly]
    filter_backends = [DjangoFilterBackend, filters.OrderingFilter]
    filterset_fields = ['property']
    ordering_fields = ['created_at', 'order']
    ordering = ['-order']

class SavedPropertyViewSet(viewsets.ReadOnlyModelViewSet):
    """
    ViewSet for global viewing of Saved Properties (Wishlists) by admins.
    """
    queryset = SavedProperty.objects.select_related('user', 'property').all()
    serializer_class = SavedPropertySerializer
    permission_classes = [IsAdminUserOrReadOnly]
    filter_backends = [DjangoFilterBackend, filters.SearchFilter, filters.OrderingFilter]
    filterset_fields = ['property', 'user']
    search_fields = ['user__email', 'user__first_name', 'user__last_name', 'property__title']
    ordering_fields = ['created_at']
    ordering = ['-created_at']

from apps.properties.analytics_models import PropertyAnalytics, HostAnalyticsSummary
from apps.properties.analytics_serializers import PropertyAnalyticsSerializer, HostAnalyticsSummarySerializer

class GlobalPropertyAnalyticsViewSet(viewsets.ReadOnlyModelViewSet):
    """Admin-only ViewSet to read all property analytics globally."""
    queryset = PropertyAnalytics.objects.select_related('property').all()
    serializer_class = PropertyAnalyticsSerializer
    permission_classes = [IsAdminUserOrReadOnly]
    filter_backends = [DjangoFilterBackend, filters.OrderingFilter]
    filterset_fields = ['property', 'date']
    ordering_fields = ['date', 'total_revenue', 'occupancy_rate']
    ordering = ['-date']

class GlobalHostAnalyticsSummaryViewSet(viewsets.ReadOnlyModelViewSet):
    """Admin-only ViewSet to read all host analytics globally."""
    queryset = HostAnalyticsSummary.objects.select_related('host').all()
    serializer_class = HostAnalyticsSummarySerializer
    permission_classes = [IsAdminUserOrReadOnly]
    filter_backends = [DjangoFilterBackend, filters.OrderingFilter]
    filterset_fields = ['host', 'period']
    ordering_fields = ['start_date', 'total_revenue', 'avg_occupancy_rate']
    ordering = ['-start_date']

@method_decorator(cache_page(60 * 5, key_prefix='property_list'), name='list')
@method_decorator(vary_on_headers('Authorization', 'Cookie'), name='list')
class PropertyViewSet(viewsets.ModelViewSet):
    queryset = Property.objects.all()
    serializer_class = PropertySerializer
    permission_classes = [IsHostOrReadOnly]
    filter_backends = [DjangoFilterBackend, filters.SearchFilter, filters.OrderingFilter]
    filterset_fields = ['country', 'city', 'property_type', 'status']
    search_fields = ['title', 'description', 'city', 'suburb']
    ordering_fields = ['price_per_night', 'created_at']
    ordering = ['-created_at']
    
    def get_serializer_class(self):
        if self.action == 'retrieve':
            return PropertyDetailSerializer
        elif self.action == 'list':
            return PropertyListSerializer
        return PropertySerializer
    
    def create(self, request, *args, **kwargs):
        """Override create to ensure user is a host and log validation errors"""
        if not request.user.is_host:
            return Response(
                {'error': 'Only hosts can create properties. Please upgrade to host first.'},
                status=status.HTTP_403_FORBIDDEN
            )
        
        # Log incoming data for debugging
        logger.info(f"Property creation attempt by user {request.user.id}: {request.data}")
        
        try:
            return super().create(request, *args, **kwargs)
        except Exception as e:
            logger.error(f"Property creation failed for user {request.user.id}: {str(e)}", exc_info=True)
            raise
    
    def perform_create(self, serializer):
        """Set host to current user and trigger async geocoding"""
        try:
            property_instance = serializer.save(host=self.request.user)
            logger.info(f"Property created successfully by user {self.request.user.id}")
            
            # Async geocode the property address if coordinates missing
            if not property_instance.location:
                try:
                    from tasks.geocoding_tasks import geocode_address_async
                    address = ', '.join(filter(None, [
                        property_instance.address,
                        property_instance.city,
                        property_instance.suburb,
                        property_instance.country,
                    ]))
                    if address:
                        geocode_address_async.delay(address, property_instance.country)
                except Exception as e:
                    logger.warning(f"Could not queue geocoding for property {property_instance.id}: {e}")
        except Exception as e:
            logger.error(f"Error in perform_create: {str(e)}", exc_info=True)
            raise
    
    def perform_update(self, serializer):
        """Ensure only the host or admin can update the property"""
        if serializer.instance.host != self.request.user and not getattr(self.request.user, 'is_staff', False):
            raise PermissionError('You can only update your own properties')
        serializer.save()
    
    def perform_destroy(self, instance):
        """Ensure only the host or admin can delete the property"""
        if instance.host != self.request.user and not getattr(self.request.user, 'is_staff', False):
            raise PermissionError('You can only delete your own properties')
        instance.delete()
    
    # Detail actions that require the host to see their own properties
    # regardless of status (e.g. editing, managing images, calendars).
    HOST_DETAIL_ACTIONS = {
        'upload_images', 'host_detail', 'booking_calendar',
        'toggle_instant_booking', 'discover_pois', 'approve', 'reject', 'delete_image',
    }

    # Detail actions visible to the public on active properties,
    # but hosts/admins may also access their own non-active ones.
    PUBLIC_DETAIL_ACTIONS = {
        'availability', 'reviews', 'pricing_calendar',
        'instant_booking_info', 'nearby_pois', 'unavailable_dates',
    }

    def get_queryset(self):
        """
        Return properties based on user role and action:
        - retrieve / public detail actions: hosts see all; public sees active
        - host detail actions: hosts see own properties regardless of status
        - update/partial_update/destroy: hosts see own properties
        - list and other actions: everyone sees active properties
        """
        action = getattr(self, 'action', None)
        user = self.request.user
        is_host = user.is_authenticated and getattr(user, 'is_host', False)
        is_admin = user.is_authenticated and getattr(user, 'is_staff', False)

        # Host management actions — host sees own, admin sees all
        if action in self.HOST_DETAIL_ACTIONS:
            if is_admin:
                return Property.objects.all()
            if is_host:
                return Property.objects.filter(host=user)
            return Property.objects.none()

        # Retrieve + public detail actions — host/admin sees all, public sees active
        if action in ('retrieve',) or action in self.PUBLIC_DETAIL_ACTIONS:
            qs = Property.objects.all()
            if is_host or is_admin:
                return qs
            return qs.filter(status='active')

        if action in ('update', 'partial_update', 'destroy'):
            # Admin sees all, hosts manage only their own
            if is_admin:
                return Property.objects.all()
            if is_host:
                return Property.objects.filter(host=user)
            return Property.objects.none()

        # List and other actions: everyone sees active properties
        qs = Property.objects.filter(status='active')
        if action == 'list':
            from apps.properties.utils import optimize_property_list_queryset
            qs = optimize_property_list_queryset(qs)
        return qs

    def filter_queryset(self, queryset):
        """
        Apply DRF filtering first, then custom Explore filters not covered by
        default filterset fields.
        """
        queryset = super().filter_queryset(queryset)
        params = self.request.query_params

        # Price range filters
        min_price = params.get('min_price')
        if min_price not in (None, ''):
            try:
                queryset = queryset.filter(price_per_night__gte=float(min_price))
            except (TypeError, ValueError):
                pass

        max_price = params.get('max_price')
        if max_price not in (None, ''):
            try:
                queryset = queryset.filter(price_per_night__lte=float(max_price))
            except (TypeError, ValueError):
                pass

        # Capacity and bedroom filters
        guests = params.get('guests')
        if guests not in (None, ''):
            try:
                queryset = queryset.filter(max_guests__gte=int(guests))
            except (TypeError, ValueError):
                pass

        bedrooms = params.get('bedrooms')
        if bedrooms not in (None, ''):
            try:
                queryset = queryset.filter(bedrooms__gte=int(bedrooms))
            except (TypeError, ValueError):
                pass

        # Rating filter (via related reviews)
        min_rating = params.get('min_rating')
        if min_rating not in (None, ''):
            try:
                queryset = queryset.filter(bookings__review__rating__gte=float(min_rating)).distinct()
            except (TypeError, ValueError):
                pass

        # Amenities filter supports comma-separated amenity IDs and/or names
        amenities_raw = params.get('amenities')
        if amenities_raw:
            amenity_tokens = [token.strip() for token in amenities_raw.split(',') if token.strip()]
            amenity_ids = [token for token in amenity_tokens if token.isdigit()]
            amenity_names = [token for token in amenity_tokens if not token.isdigit()]

            amenity_filter = Q()
            if amenity_ids:
                amenity_filter |= Q(amenities__id__in=amenity_ids)
            if amenity_names:
                amenity_filter |= Q(amenities__name__in=amenity_names)

            if amenity_filter:
                queryset = queryset.filter(amenity_filter).distinct()

        # Optional geospatial radius filter from Explore clients
        lat = params.get('lat', params.get('latitude'))
        lon = params.get('lon', params.get('longitude'))
        radius_km = params.get('radius_km', params.get('radius'))
        if lat not in (None, '') and lon not in (None, ''):
            try:
                lat_f = float(lat)
                lon_f = float(lon)
                radius_f = float(radius_km) if radius_km not in (None, '') else 10.0
                user_point = Point(lon_f, lat_f, srid=4326)
                queryset = queryset.annotate(distance=Distance('location', user_point)).filter(
                    distance__lte=radius_f * 1000
                ).order_by('distance')
            except (TypeError, ValueError):
                pass

        return queryset
    
    @action(detail=True, methods=['post'], permission_classes=[IsAuthenticated])
    def upload_images(self, request, pk=None):
        """Upload multiple images for a property"""
        property_obj = self.get_object()
        
        # Check if user is the owner
        if property_obj.host_id != request.user.id:
            return Response(
                {'error': 'You can only upload images for your own properties'},
                status=status.HTTP_403_FORBIDDEN
            )
        
        files = request.FILES.getlist('images')
        if not files:
            return Response(
                {'error': 'No images provided'},
                status=status.HTTP_400_BAD_REQUEST
            )
        
        if len(files) > 10:
            return Response(
                {'error': 'Maximum 10 images per property'},
                status=status.HTTP_400_BAD_REQUEST
            )

        existing_count = property_obj.images.count()
        if existing_count + len(files) > MAX_PROPERTY_IMAGES:
            return Response(
                {'error': f'Maximum {MAX_PROPERTY_IMAGES} images per property. Remove some images before uploading more.'},
                status=status.HTTP_400_BAD_REQUEST
            )
        
        created_images = []
        try:
            with transaction.atomic():
                for idx, file in enumerate(files):
                    # Centralized validation (size, dimensions, format)
                    validate_image_file(file)

                    property_image = PropertyImage.objects.create(
                        property=property_obj,
                        image=file,
                        order=existing_count + idx
                    )
                    created_images.append(property_image)
            
            # Queue image processing task
            from tasks.image_tasks import process_property_images
            process_property_images.delay(property_obj.id)
            
            serializer = PropertyImageSerializer(created_images, many=True, context={'request': request})
            return Response(
                {'images': serializer.data, 'message': f'{len(created_images)} images uploaded successfully'},
                status=status.HTTP_201_CREATED
            )
        except ValidationError as exc:
            return Response(
                {'error': exc.message if hasattr(exc, 'message') else str(exc)},
                status=status.HTTP_400_BAD_REQUEST
            )
        except Exception as e:
            logger.error(f'Error uploading images for property {pk}: {str(e)}')
            return Response(
                {'error': 'Error uploading images'},
                status=status.HTTP_500_INTERNAL_SERVER_ERROR
            )

    @action(detail=True, methods=['post'], permission_classes=[IsAuthenticated])
    def delete_image(self, request, pk=None):
        """Delete an existing property image owned by the current host."""
        property_obj = self.get_object()

        if property_obj.host_id != request.user.id:
            return Response(
                {'error': 'You can only manage images for your own properties'},
                status=status.HTTP_403_FORBIDDEN
            )

        image_id = request.data.get('image_id')
        if not image_id:
            return Response(
                {'error': 'image_id is required'},
                status=status.HTTP_400_BAD_REQUEST
            )

        try:
            image = PropertyImage.objects.get(id=image_id, property=property_obj)
            image.delete()
            return Response({'message': 'Image deleted successfully'})
        except PropertyImage.DoesNotExist:
            return Response(
                {'error': 'Image not found for this property'},
                status=status.HTTP_404_NOT_FOUND
            )
    
    @action(detail=False, methods=['get'], permission_classes=[AllowAny])
    def flexible_search(self, request):
        """
        Search properties with flexible dates
        GET /api/v1/properties/flexible_search/?check_in=2026-02-01&check_out=2026-02-05&flexibility=flexible_days&days=3
        
        Parameters:
        - check_in: Desired check-in date (YYYY-MM-DD)
        - check_out: Desired check-out date (YYYY-MM-DD)
        - flexibility: Type of flexibility ('exact', 'flexible_days', 'weekend', 'month')
        - days: Number of days flexibility (for flexible_days type, default: 3)
        - property_type: Optional filter
        - min_price: Optional minimum price filter
        - max_price: Optional maximum price filter
        - guests: Optional minimum guests filter
        - bedrooms: Optional minimum bedrooms filter
        - city: Optional city filter
        - country: Optional country filter
        - amenities: Optional comma-separated amenity IDs or names
        - lat: Optional latitude for geo-radius search
        - lon: Optional longitude for geo-radius search
        - radius_km: Optional radius in km (default: 10, requires lat/lon)
        """
        check_in = request.query_params.get('check_in')
        check_out = request.query_params.get('check_out')
        flexibility = request.query_params.get('flexibility', 'exact')
        days = request.query_params.get('days', '3')
        
        if not check_in or not check_out:
            return Response(
                {'error': 'check_in and check_out dates are required (format: YYYY-MM-DD)'},
                status=status.HTTP_400_BAD_REQUEST
            )
        
        # Validate flexibility type
        valid_types = ['exact', 'flexible_days', 'weekend', 'month']
        if flexibility not in valid_types:
            return Response(
                {'error': f'flexibility must be one of: {", ".join(valid_types)}'},
                status=status.HTTP_400_BAD_REQUEST
            )
        
        try:
            flexibility_days = int(days)
            if flexibility_days < 0 or flexibility_days > 14:
                return Response(
                    {'error': 'days must be between 0 and 14'},
                    status=status.HTTP_400_BAD_REQUEST
                )
        except ValueError:
            return Response(
                {'error': 'days must be a valid integer'},
                status=status.HTTP_400_BAD_REQUEST
            )
        
        # Build filters
        filters = {}
        if request.query_params.get('property_type'):
            filters['property_type'] = request.query_params.get('property_type')
        if request.query_params.get('min_price'):
            try:
                filters['min_price'] = float(request.query_params.get('min_price'))
            except ValueError:
                pass
        if request.query_params.get('max_price'):
            try:
                filters['max_price'] = float(request.query_params.get('max_price'))
            except ValueError:
                pass
        if request.query_params.get('guests'):
            try:
                filters['guests'] = int(request.query_params.get('guests'))
            except ValueError:
                pass
        if request.query_params.get('bedrooms'):
            try:
                filters['bedrooms'] = int(request.query_params.get('bedrooms'))
            except ValueError:
                pass
        if request.query_params.get('city'):
            filters['city'] = request.query_params.get('city')
        if request.query_params.get('country'):
            filters['country'] = request.query_params.get('country')
        if request.query_params.get('amenities'):
            filters['amenities'] = request.query_params.get('amenities')
        if request.query_params.get('lat') and request.query_params.get('lon'):
            try:
                filters['lat'] = float(request.query_params.get('lat'))
                filters['lon'] = float(request.query_params.get('lon'))
                filters['radius_km'] = float(request.query_params.get('radius_km', 10))
            except ValueError:
                pass
        
        # Perform flexible date search
        try:
            from services.flexible_date_search import FlexibleDateSearch
            results = FlexibleDateSearch.search_properties_with_flexible_dates(
                check_in=check_in,
                check_out=check_out,
                flexibility_type=flexibility,
                flexibility_days=flexibility_days,
                filters=filters
            )
            
            # Add price range summary
            price_summary = FlexibleDateSearch.get_price_range_summary(results)
            results['price_summary'] = price_summary
            
            return Response(results)
            
        except Exception as e:
            logger.error(f"Error in flexible date search: {e}")
            return Response(
                {'error': 'Failed to perform flexible date search', 'detail': str(e)},
                status=status.HTTP_500_INTERNAL_SERVER_ERROR
            )
    
    @action(detail=False, methods=['get'], permission_classes=[AllowAny])
    def search_nearby(self, request):
        """Search for properties within a radius"""
        lat = request.query_params.get('lat')
        lon = request.query_params.get('lon')
        radius = request.query_params.get('radius', 10)  # km
        
        if not lat or not lon:
            return Response(
                {'error': 'lat and lon parameters are required'},
                status=status.HTTP_400_BAD_REQUEST
            )
        
        try:
            point = Point(float(lon), float(lat))
            properties = Property.objects.filter(
                status='active',
                location__distance_lte=(point, int(radius) * 1000)
            ).annotate(
                distance=Distance('location', point)
            ).order_by('distance')
            
            serializer = PropertyListSerializer(properties, many=True)
            return Response(serializer.data)
        except ValueError:
            return Response(
                {'error': 'Invalid lat/lon values'},
                status=status.HTTP_400_BAD_REQUEST
            )
    
    @action(detail=True, methods=['get'], permission_classes=[AllowAny])
    def availability(self, request, pk=None):
        """Check property availability for given dates"""
        property_obj = self.get_object()
        check_in = request.query_params.get('check_in')
        check_out = request.query_params.get('check_out')
        
        if not check_in or not check_out:
            return Response(
                {'error': 'check_in and check_out dates are required'},
                status=status.HTTP_400_BAD_REQUEST
            )
        
        try:
            from datetime import datetime
            check_in_date = datetime.strptime(check_in, '%Y-%m-%d').date()
            check_out_date = datetime.strptime(check_out, '%Y-%m-%d').date()
        except ValueError:
            return Response(
                {'error': 'Invalid date format. Use YYYY-MM-DD'},
                status=status.HTTP_400_BAD_REQUEST
            )
        
        # Check if property is active
        if property_obj.status != 'active':
            return Response({
                'available': False,
                'reason': 'Property is not active'
            })
        
        # Check booking availability
        from utils.helpers import is_booking_date_available
        available = is_booking_date_available(property_obj, check_in_date, check_out_date)
        
        response_data = {
            'available': available,
            'property_id': property_obj.id,
            'check_in': check_in,
            'check_out': check_out,
        }
        
        if available:
            # Calculate pricing with dynamic pricing support
            from services.pricing_service import PricingService
            try:
                pricing = PricingService.calculate_price_for_booking(
                    property_obj, check_in_date, check_out_date
                )
                from utils.helpers import calculate_nights
                nights = calculate_nights(check_in_date, check_out_date)
                
                # Get system config for service fee
                from apps.admin_dashboard.models import SystemConfiguration
                config = SystemConfiguration.get_config()
                from decimal import Decimal
                service_fee = Decimal(str(config.service_fee))
                commission_rate = Decimal(str(config.commission_rate))
                nightly_total = Decimal(str(pricing['nightly_total']))
                fees_total = Decimal(str(pricing['total_fees']))
                taxes_total = Decimal(str(pricing['total_taxes']))
                
                # Calculate commission and grand total
                commission_fee = (nightly_total + service_fee) * commission_rate
                grand_total = nightly_total + fees_total + taxes_total + service_fee
                
                response_data.update({
                    'nights': nights,
                    'base_price_per_night': pricing['base_price_per_night'],
                    'adjusted_price_per_night': pricing['adjusted_price_per_night'],
                    'has_dynamic_pricing': pricing['total_adjustments'] != 0,
                    'pricing': {
                        'nightly_total': str(nightly_total),
                        'fees': str(fees_total),
                        'taxes': str(taxes_total),
                        'service_fee': str(service_fee),
                        'commission_fee': str(commission_fee),
                        'grand_total': str(grand_total),
                        'fee_breakdown': pricing['fee_breakdown'],
                        'tax_breakdown': pricing['tax_breakdown'],
                        'applied_pricing_rules': pricing['applied_rules'],
                    }
                })
            except Exception as e:
                # Fallback to static pricing
                logger.warning(f"Dynamic pricing failed for property {property_obj.id}: {e}")
                from utils.helpers import calculate_nights, calculate_booking_total
                nights = calculate_nights(check_in_date, check_out_date)
                totals = calculate_booking_total(property_obj.price_per_night, nights)
                response_data.update({
                    'nights': nights,
                    'price_per_night': property_obj.price_per_night,
                    'has_dynamic_pricing': False,
                    'pricing': {
                        'nightly_total': str(totals['nightly_total']),
                        'service_fee': str(totals['service_fee']),
                        'commission_fee': str(totals['commission_fee']),
                        'grand_total': str(totals['grand_total']),
                    }
                })
        else:
            response_data['reason'] = 'Property is already booked for these dates'
        
        return Response(response_data)
    
    @action(detail=True, methods=['get'], url_path='unavailable-dates', permission_classes=[AllowAny])
    def unavailable_dates(self, request, pk=None):
        """
        Return list of unavailable dates for a property (for calendar blocking).
        GET /api/v1/properties/{id}/unavailable-dates/?start=YYYY-MM-DD&end=YYYY-MM-DD
        Returns dates that cannot be selected as check-in dates.
        """
        from datetime import datetime, timedelta
        from apps.bookings.models import Booking

        property_obj = self.get_object()

        start_str = request.query_params.get('start')
        end_str = request.query_params.get('end')

        try:
            start_date = datetime.strptime(start_str, '%Y-%m-%d').date() if start_str else datetime.now().date()
            end_date = datetime.strptime(end_str, '%Y-%m-%d').date() if end_str else start_date + timedelta(days=180)
        except ValueError:
            return Response({'error': 'Invalid date format. Use YYYY-MM-DD'}, status=status.HTTP_400_BAD_REQUEST)

        bookings = Booking.objects.filter(
            rental_property=property_obj,
            status__in=['confirmed', 'pending'],
            check_out__gt=start_date,
            check_in__lt=end_date,
        )

        unavailable = set()
        for booking in bookings:
            current = max(booking.check_in, start_date)
            end = min(booking.check_out, end_date)
            while current < end:
                unavailable.add(current.strftime('%Y-%m-%d'))
                current += timedelta(days=1)

        return Response({
            'property_id': property_obj.id,
            'start': start_date.strftime('%Y-%m-%d'),
            'end': end_date.strftime('%Y-%m-%d'),
            'unavailable_dates': sorted(unavailable),
        })
    
    @action(detail=False, methods=['get', 'post'], permission_classes=[IsAuthenticated])
    def saved(self, request):
        """Get or save user's wishlist properties"""
        if request.method == 'GET':
            # Get saved properties
            saved = SavedProperty.objects.filter(user=request.user).select_related('property')
            serializer = SavedPropertySerializer(saved, many=True)
            return Response({'results': serializer.data, 'count': saved.count()})
        
        elif request.method == 'POST':
            # Save a property
            serializer = SavedPropertySerializer(data=request.data, context={'request': request})
            if serializer.is_valid():
                try:
                    serializer.save()
                    return Response(serializer.data, status=status.HTTP_201_CREATED)
                except IntegrityError:
                    return Response(
                        {'error': 'Property already saved'},
                        status=status.HTTP_400_BAD_REQUEST
                    )
            return Response(serializer.errors, status=status.HTTP_400_BAD_REQUEST)
    
    @action(detail=True, methods=['delete'], permission_classes=[IsAuthenticated], url_path='saved')
    def unsave_property(self, request, pk=None):
        """Remove property from wishlist"""
        try:
            saved = SavedProperty.objects.get(user=request.user, property_id=pk)
            saved.delete()
            return Response(
                {'message': 'Property removed from wishlist'},
                status=status.HTTP_204_NO_CONTENT
            )
        except SavedProperty.DoesNotExist:
            return Response(
                {'error': 'Property not in wishlist'},
                status=status.HTTP_404_NOT_FOUND
            )
    
    @action(detail=True, methods=['get'], permission_classes=[IsAuthenticated])
    def is_saved(self, request, pk=None):
        """Check if property is saved by user"""
        is_saved = SavedProperty.objects.filter(
            user=request.user,
            property_id=pk
        ).exists()
        return Response({'is_saved': is_saved})
    
    @action(detail=False, methods=['post'], permission_classes=[AllowAny])
    def geocode(self, request):
        """
        Geocode an address to get coordinates
        POST /api/v1/properties/geocode/
        Body: {"address": "123 Main St, Harare, Zimbabwe", "country": "ZW"}
        """
        address = request.data.get('address')
        country = request.data.get('country')
        
        if not address:
            return Response(
                {'error': 'Address is required'},
                status=status.HTTP_400_BAD_REQUEST
            )
        
        result = GeocodingService.geocode_address(address, country)
        
        if result:
            return Response(result)
        else:
            return Response(
                {'error': 'Could not geocode address'},
                status=status.HTTP_404_NOT_FOUND
            )
    
    @action(detail=False, methods=['post'], permission_classes=[AllowAny])
    def reverse_geocode(self, request):
        """
        Reverse geocode coordinates to get address
        POST /api/v1/properties/reverse_geocode/
        Body: {"latitude": -17.8252, "longitude": 31.0335}
        """
        lat = request.data.get('latitude')
        lon = request.data.get('longitude')
        
        if lat is None or lon is None:
            return Response(
                {'error': 'Both latitude and longitude are required'},
                status=status.HTTP_400_BAD_REQUEST
            )
        
        try:
            lat = float(lat)
            lon = float(lon)
        except (TypeError, ValueError):
            return Response(
                {'error': 'Invalid coordinate values'},
                status=status.HTTP_400_BAD_REQUEST
            )
        
        if not GeocodingService.validate_coordinates(lat, lon):
            return Response(
                {'error': 'Coordinates out of valid range'},
                status=status.HTTP_400_BAD_REQUEST
            )
        
        result = GeocodingService.reverse_geocode(lat, lon)
        
        if result:
            return Response(result)
        else:
            return Response(
                {'error': 'Could not reverse geocode coordinates'},
                status=status.HTTP_404_NOT_FOUND
            )
    
    @action(detail=False, methods=['get'], permission_classes=[AllowAny])
    def location_suggestions(self, request):
        """
        Get location autocomplete suggestions
        GET /api/v1/properties/location_suggestions/?q=harare&country=ZW&limit=5
        """
        query = request.query_params.get('q', '')
        country = request.query_params.get('country')
        limit = int(request.query_params.get('limit', 5))
        
        if not query or len(query) < 2:
            return Response(
                {'error': 'Query must be at least 2 characters'},
                status=status.HTTP_400_BAD_REQUEST
            )
        
        suggestions = GeocodingService.get_location_suggestions(query, country, limit)
        return Response({'suggestions': suggestions})
    
    @action(detail=False, methods=['get'], permission_classes=[IsAuthenticated])
    def host_properties(self, request):
        """
        Get all properties for the authenticated host
        GET /api/v1/properties/host_properties/
        """
        if not request.user.is_host:
            return Response(
                {'error': 'Only hosts can access this endpoint'},
                status=status.HTTP_403_FORBIDDEN
            )
        
        from apps.properties.utils import (
            annotate_properties_with_host_stats,
            optimize_property_list_queryset,
        )
        properties = annotate_properties_with_host_stats(
            optimize_property_list_queryset(Property.objects.filter(host=request.user))
        ).order_by('-created_at')
        data = HostPropertyListSerializer(properties, many=True, context={'request': request}).data
        return Response({
            'results': data,
            'count': len(data),
        })
    
    @action(detail=True, methods=['get'], permission_classes=[IsAuthenticated])
    def host_detail(self, request, pk=None):
        """
        Host-only detail that bypasses public status filtering.
        GET /api/v1/properties/{id}/host_detail/
        """
        property_obj = self.get_object()
        if not (request.user == property_obj.host or getattr(request.user, 'is_admin_user', False)):
            return Response(
                {'error': 'You do not have permission to view this property'},
                status=status.HTTP_403_FORBIDDEN
            )
        serializer = PropertyDetailSerializer(property_obj, context={'request': request})
        return Response(serializer.data)
    
    @action(detail=False, methods=['get'], permission_classes=[IsAuthenticated])
    def host_analytics(self, request):
        """
        Get comprehensive analytics for host
        GET /api/v1/properties/host_analytics/
        """
        if not request.user.is_host:
            return Response(
                {'error': 'Only hosts can access this endpoint'},
                status=status.HTTP_403_FORBIDDEN
            )
        
        overview = HostAnalyticsService.get_host_overview(request.user)
        return Response(overview)
    
    @action(detail=False, methods=['get'], permission_classes=[IsAuthenticated])
    def host_earnings(self, request):
        """
        Get earnings breakdown by period
        GET /api/v1/properties/host_earnings/?period=month
        """
        if not request.user.is_host:
            return Response(
                {'error': 'Only hosts can access this endpoint'},
                status=status.HTTP_403_FORBIDDEN
            )
        
        period = request.query_params.get('period', 'month')
        earnings = HostAnalyticsService.get_earnings_breakdown(request.user, period)
        return Response({'earnings': earnings})
    
    @action(detail=False, methods=['get'], permission_classes=[IsAuthenticated])
    def property_performance(self, request):
        """
        Get performance metrics for all host properties
        GET /api/v1/properties/property_performance/
        """
        if not request.user.is_host:
            return Response(
                {'error': 'Only hosts can access this endpoint'},
                status=status.HTTP_403_FORBIDDEN
            )
        
        performance = HostAnalyticsService.get_property_performance(request.user)
        return Response({'properties': performance})
    
    @action(detail=True, methods=['get'], permission_classes=[IsAuthenticated])
    def booking_calendar(self, request, pk=None):
        """
        Get booking calendar for a specific property
        GET /api/v1/properties/{id}/booking_calendar/?start=2024-01-01&end=2024-03-31
        """
        property_obj = self.get_object()
        
        # Only host or admin can view calendar
        if not (request.user == property_obj.host or request.user.is_admin_user):
            return Response(
                {'error': 'You do not have permission to view this calendar'},
                status=status.HTTP_403_FORBIDDEN
            )
        
        from datetime import datetime
        start_date_str = request.query_params.get('start')
        end_date_str = request.query_params.get('end')
        
        start_date = None
        end_date = None
        
        if start_date_str:
            try:
                start_date = datetime.strptime(start_date_str, '%Y-%m-%d').date()
            except ValueError:
                return Response(
                    {'error': 'Invalid start date format. Use YYYY-MM-DD'},
                    status=status.HTTP_400_BAD_REQUEST
                )
        
        if end_date_str:
            try:
                end_date = datetime.strptime(end_date_str, '%Y-%m-%d').date()
            except ValueError:
                return Response(
                    {'error': 'Invalid end date format. Use YYYY-MM-DD'},
                    status=status.HTTP_400_BAD_REQUEST
                )
        
        calendar_data = HostAnalyticsService.get_booking_calendar(
            property_obj.id, start_date, end_date
        )
        return Response(calendar_data)
    
    @action(detail=False, methods=['get'], permission_classes=[IsAuthenticated])
    def upcoming_checkins(self, request):
        """
        Get upcoming check-ins for host
        GET /api/v1/properties/upcoming_checkins/?days=7
        """
        if not request.user.is_host:
            return Response(
                {'error': 'Only hosts can access this endpoint'},
                status=status.HTTP_403_FORBIDDEN
            )
        
        days = int(request.query_params.get('days', 7))
        check_ins = HostAnalyticsService.get_upcoming_check_ins(request.user, days)
        return Response({'upcoming_checkins': check_ins})
    
    @action(detail=False, methods=['get'], permission_classes=[IsAuthenticated])
    def pending_actions(self, request):
        """
        Get pending actions requiring host attention
        GET /api/v1/properties/pending_actions/
        """
        if not request.user.is_host:
            return Response(
                {'error': 'Only hosts can access this endpoint'},
                status=status.HTTP_403_FORBIDDEN
            )
        
        pending = HostAnalyticsService.get_pending_actions(request.user)
        return Response(pending)
    
    @action(detail=True, methods=['get'], permission_classes=[AllowAny])
    def reviews(self, request, pk=None):
        """
        Get all reviews for a specific property
        GET /api/v1/properties/{id}/reviews/
        """
        property_obj = self.get_object()
        
        # Get all bookings for this property that have reviews
        bookings = Booking.objects.filter(rental_property=property_obj)
        reviews = Review.objects.filter(booking__in=bookings).select_related(
            'guest', 'booking'
        ).order_by('-created_at')
        
        serializer = ReviewSerializer(reviews, many=True, context={'request': request})
        return Response(serializer.data)
    
    @action(detail=True, methods=['get'], permission_classes=[AllowAny])
    def pricing_calendar(self, request, pk=None):
        """
        Get pricing calendar for a property showing daily prices.
        Accepts either:
          ?start_date=YYYY-MM-DD&end_date=YYYY-MM-DD
          ?month=M&year=YYYY  (computes first/last day of month)
        """
        import calendar as cal
        property_obj = self.get_object()
        start_date = request.query_params.get('start_date')
        end_date = request.query_params.get('end_date')

        # Support month/year shorthand
        if not start_date or not end_date:
            month = request.query_params.get('month')
            year = request.query_params.get('year')
            if month and year:
                try:
                    m, y = int(month), int(year)
                    last_day = cal.monthrange(y, m)[1]
                    start_date = f'{y}-{m:02d}-01'
                    end_date = f'{y}-{m:02d}-{last_day:02d}'
                except (ValueError, TypeError):
                    return Response(
                        {'error': 'Invalid month/year values'},
                        status=status.HTTP_400_BAD_REQUEST
                    )
            else:
                return Response(
                    {'error': 'Provide start_date & end_date, or month & year'},
                    status=status.HTTP_400_BAD_REQUEST
                )
        
        try:
            from services.pricing_service import PricingService
            calendar = PricingService.get_price_calendar(property_obj, start_date, end_date)
            return Response({
                'property_id': property_obj.id,
                'start_date': start_date,
                'end_date': end_date,
                'calendar': calendar,
            })
        except ValueError as e:
            return Response(
                {'error': f'Invalid date format: {str(e)}'},
                status=status.HTTP_400_BAD_REQUEST
            )
        except Exception as e:
            logger.error(f"Error generating pricing calendar: {e}")
            return Response(
                {'error': 'Failed to generate pricing calendar'},
                status=status.HTTP_500_INTERNAL_SERVER_ERROR
            )
    
    @action(detail=True, methods=['get'], permission_classes=[AllowAny])
    def instant_booking_info(self, request, pk=None):
        """
        Get instant booking information for a property
        GET /api/v1/properties/{id}/instant_booking_info/
        """
        property_obj = self.get_object()
        
        try:
            from services.instant_booking_service import InstantBookingService
            guest = request.user if request.user.is_authenticated else None
            info = InstantBookingService.get_instant_booking_info(property_obj, guest)
            return Response(info)
        except Exception as e:
            logger.error(f"Error getting instant booking info: {e}")
            return Response(
                {'error': 'Failed to get instant booking information'},
                status=status.HTTP_500_INTERNAL_SERVER_ERROR
            )
    
    @action(detail=True, methods=['post'], permission_classes=[IsAuthenticated])
    def toggle_instant_booking(self, request, pk=None):
        """
        Toggle instant booking on/off for a property (host only)
        POST /api/v1/properties/{id}/toggle_instant_booking/
        Body: {"enabled": true/false, "requirements": {...}}
        """
        property_obj = self.get_object()
        
        # Check if user is the host
        if request.user != property_obj.host and not request.user.is_admin_user:
            return Response(
                {'error': 'Only the property host can modify instant booking settings'},
                status=status.HTTP_403_FORBIDDEN
            )
        
        enabled = request.data.get('enabled')
        if enabled is None:
            return Response(
                {'error': 'enabled field is required'},
                status=status.HTTP_400_BAD_REQUEST
            )
        
        property_obj.instant_booking_enabled = enabled
        
        # Update requirements if provided
        if 'requirements' in request.data:
            try:
                from services.instant_booking_service import InstantBookingService
                InstantBookingService.set_instant_booking_requirements(
                    property_obj,
                    request.data['requirements']
                )
            except Exception as e:
                logger.error(f"Error setting instant booking requirements: {e}")
                return Response(
                    {'error': 'Failed to update requirements'},
                    status=status.HTTP_400_BAD_REQUEST
                )
        
        property_obj.save(update_fields=['instant_booking_enabled'])
        
        logger.info(f"Instant booking {'enabled' if enabled else 'disabled'} for property {property_obj.id}")
        
        return Response({
            'message': f'Instant booking {"enabled" if enabled else "disabled"}',
            'instant_booking_enabled': property_obj.instant_booking_enabled,
            'instant_booking_requirements': property_obj.instant_booking_requirements
        })
    
    @action(detail=True, methods=['get'], permission_classes=[AllowAny])
    def nearby_pois(self, request, pk=None):
        """
        Get nearby points of interest for a property
        GET /api/v1/properties/{id}/nearby_pois/?radius_km=5&poi_types=restaurant,cafe
        """
        property_obj = self.get_object()
        
        # Get parameters
        radius_km = float(request.query_params.get('radius_km', 5))
        poi_types = request.query_params.get('poi_types', '').split(',') if request.query_params.get('poi_types') else None
        recommended_only = request.query_params.get('recommended_only', 'false').lower() == 'true'
        
        try:
            from services.poi_service import POIService
            
            # Get POIs grouped by category
            pois_by_category = POIService.get_pois_by_category(property_obj, radius_km=radius_km)
            
            # Filter if needed
            if poi_types:
                poi_types = [t.strip() for t in poi_types if t.strip()]
                pois_by_category = {k: v for k, v in pois_by_category.items() if k in poi_types}
            
            if recommended_only:
                # Filter to only recommended POIs
                for category in pois_by_category:
                    pois_by_category[category] = [
                        poi for poi in pois_by_category[category] if poi['is_recommended']
                    ]
            
            # Count total POIs
            total_pois = sum(len(pois) for pois in pois_by_category.values())
            
            return Response({
                'property_id': property_obj.id,
                'radius_km': radius_km,
                'total_pois': total_pois,
                'pois_by_category': pois_by_category
            })
        except Exception as e:
            logger.error(f"Error getting nearby POIs: {e}")
            return Response(
                {'error': 'Failed to get nearby POIs'},
                status=status.HTTP_500_INTERNAL_SERVER_ERROR
            )
    
    @action(detail=True, methods=['post'], permission_classes=[IsAuthenticated])
    def discover_pois(self, request, pk=None):
        """
        Discover and associate POIs with property (host only)
        POST /api/v1/properties/{id}/discover_pois/
        Body: {"radius_km": 5, "source": "auto"}
        """
        property_obj = self.get_object()
        
        # Check if user is the host
        if request.user != property_obj.host and not request.user.is_admin_user:
            return Response(
                {'error': 'Only the property host can discover POIs'},
                status=status.HTTP_403_FORBIDDEN
            )
        
        radius_km = float(request.data.get('radius_km', 5))
        source = request.data.get('source', 'auto')
        
        try:
            from services.poi_service import POIService
            
            # If source is explicitly OSM or Google, import first
            if source == 'osm':
                POIService.import_from_openstreetmap(property_obj, radius_meters=int(radius_km * 1000))
            elif source == 'google':
                from apps.admin_dashboard.models import SystemConfiguration
                config = SystemConfiguration.load()
                api_key = getattr(config, 'google_places_api_key', None)
                if api_key:
                    POIService.import_from_google_places(property_obj, api_key, radius_meters=int(radius_km * 1000))
            
            # associate_pois_with_property auto-imports from OSM if DB is empty
            count = POIService.associate_pois_with_property(
                property_obj,
                radius_km=radius_km
            )
            
            logger.info(f"Discovered {count} POIs for property {property_obj.id}")
            
            return Response({
                'message': f'Discovered {count} nearby points of interest',
                'count': count
            })
        except Exception as e:
            logger.error(f"Error discovering POIs: {e}")
            return Response(
                {'error': 'Failed to discover POIs'},
                status=status.HTTP_500_INTERNAL_SERVER_ERROR
            )
    
    @action(detail=True, methods=['post'], permission_classes=[IsAuthenticated])
    def approve(self, request, pk=None):
        """Admin action to approve a property"""
        if not request.user.is_staff:
            return Response(
                {'error': 'Only admin users can approve properties'},
                status=status.HTTP_403_FORBIDDEN
            )
        
        property_obj = self.get_object()
        property_obj.status = 'active'
        property_obj.save()
        
        # Log the action
        from django.contrib.contenttypes.models import ContentType
        from services.audit_logger import AuditLoggerService
        content_type = ContentType.objects.get_for_model(Property)
        AuditLoggerService.log_action(
            user=request.user,
            action='approve',
            content_type=content_type,
            object_id=property_obj.id,
            changes={'status': 'active', 'approved_by': request.user.id}
        )
        
        serializer = self.get_serializer(property_obj)
        return Response(serializer.data)
    
    @action(detail=True, methods=['post'], permission_classes=[IsAuthenticated])
    def reject(self, request, pk=None):
        """Admin action to reject a property"""
        if not request.user.is_staff:
            return Response(
                {'error': 'Only admin users can reject properties'},
                status=status.HTTP_403_FORBIDDEN
            )
        
        property_obj = self.get_object()
        reason = request.data.get('reason', 'Rejected by admin')
        
        property_obj.status = 'rejected'
        property_obj.save()
        
        # Log the action
        from django.contrib.contenttypes.models import ContentType
        from services.audit_logger import AuditLoggerService
        content_type = ContentType.objects.get_for_model(Property)
        AuditLoggerService.log_action(
            user=request.user,
            action='reject',
            content_type=content_type,
            object_id=property_obj.id,
            changes={'status': 'rejected', 'reason': reason, 'rejected_by': request.user.id}
        )
        
        serializer = self.get_serializer(property_obj)
        return Response(serializer.data)


# Additional view classes for search and filtering

class PropertySearchView(APIView):
    """
    Search properties by title, description, city, etc.
    GET /api/v1/properties/search/?q=searchterm
    """
    permission_classes = [AllowAny]
    
    def get(self, request):
        query = request.query_params.get('q', '')
        
        if not query or len(query) < 2:
            return Response(
                {'error': 'Search query must be at least 2 characters'},
                status=status.HTTP_400_BAD_REQUEST
            )
        
        properties = Property.objects.filter(
            status='active'
        ).filter(
            Q(title__icontains=query) |
            Q(description__icontains=query) |
            Q(city__icontains=query) |
            Q(country__icontains=query) |
            Q(suburb__icontains=query)
        )
        
        serializer = PropertyListSerializer(properties, many=True, context={'request': request})
        return Response({
            'results': serializer.data,
            'count': properties.count()
        })


class PropertyFilterView(APIView):
    """
    Filter properties by various criteria
    GET /api/v1/properties/filter/?property_type=house&min_price=50&max_price=200
    """
    permission_classes = [AllowAny]
    
    def get(self, request):
        properties = Property.objects.filter(status='active')
        
        # Filter by property type
        property_type = request.query_params.get('property_type')
        if property_type:
            properties = properties.filter(property_type=property_type)
        
        # Filter by price range
        min_price = request.query_params.get('min_price')
        max_price = request.query_params.get('max_price')
        try:
            if min_price:
                properties = properties.filter(price_per_night__gte=float(min_price))
            if max_price:
                properties = properties.filter(price_per_night__lte=float(max_price))
        except (ValueError, TypeError):
            return Response(
                {'error': 'Invalid price value'},
                status=status.HTTP_400_BAD_REQUEST
            )
        
        # Filter by bedrooms
        bedrooms = request.query_params.get('bedrooms')
        try:
            if bedrooms:
                properties = properties.filter(bedrooms__gte=int(bedrooms))
        except (ValueError, TypeError):
            return Response(
                {'error': 'Invalid bedrooms value'},
                status=status.HTTP_400_BAD_REQUEST
            )
        
        # Filter by guests
        guests = request.query_params.get('guests')
        try:
            if guests:
                properties = properties.filter(max_guests__gte=int(guests))
        except (ValueError, TypeError):
            return Response(
                {'error': 'Invalid guests value'},
                status=status.HTTP_400_BAD_REQUEST
            )
        
        # Filter by country
        country = request.query_params.get('country')
        if country:
            properties = properties.filter(country__iexact=country)
        
        # Filter by city
        city = request.query_params.get('city')
        if city:
            properties = properties.filter(city__icontains=city)
        
        serializer = PropertyListSerializer(properties, many=True, context={'request': request})
        return Response({
            'results': serializer.data,
            'count': properties.count()
        })


class FeaturedPropertiesView(APIView):
    """
    Get featured/popular properties
    GET /api/v1/properties/featured/
    """
    permission_classes = [AllowAny]
    
    def get(self, request):
        from django.db.models import Count, Avg
        from apps.reviews.models import Review
        from apps.bookings.models import Booking
        
        # Get properties with most bookings and high ratings
        properties = Property.objects.filter(status='active').annotate(
            booking_count=Count('bookings')
        ).order_by('-booking_count')[:10]
        
        serializer = PropertyListSerializer(properties, many=True, context={'request': request})
        return Response({
            'results': serializer.data,
            'count': properties.count()
        })
