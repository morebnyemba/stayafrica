"""
Two-Factor Authentication Serializers
"""
from rest_framework import serializers
from django.contrib.auth import get_user_model

User = get_user_model()


class TwoFactorSetupSerializer(serializers.Serializer):
    """Serializer for 2FA setup response"""
    secret = serializers.CharField(read_only=True)
    qr_code = serializers.CharField(read_only=True)
    backup_codes = serializers.ListField(
        child=serializers.CharField(),
        read_only=True
    )
    
    class Meta:
        fields = ['secret', 'qr_code', 'backup_codes']


class TwoFactorVerifySerializer(serializers.Serializer):
    """Serializer for verifying TOTP token"""
    token = serializers.CharField(
        max_length=6,
        min_length=6,
        required=True,
        help_text="6-digit TOTP code from authenticator app"
    )
    
    def validate_token(self, value):
        """Validate token is numeric"""
        if not value.isdigit():
            raise serializers.ValidationError("Token must be 6 digits")
        return value


class TwoFactorEnableSerializer(serializers.Serializer):
    """Serializer for enabling 2FA"""
    token = serializers.CharField(
        max_length=6,
        min_length=6,
        required=True,
        help_text="6-digit TOTP code to verify setup"
    )
    
    def validate_token(self, value):
        """Validate token is numeric"""
        if not value.isdigit():
            raise serializers.ValidationError("Token must be 6 digits")
        return value


class _ConfirmIdentitySerializer(serializers.Serializer):
    """
    Confirms a sensitive 2FA change. Accounts with a password confirm with it;
    accounts created through Google/Facebook/Apple have no password, so they
    confirm with a current authenticator code instead.
    """
    password = serializers.CharField(write_only=True, required=False, allow_blank=True)
    token = serializers.CharField(required=False, allow_blank=True, help_text="6-digit authenticator code")


class TwoFactorDisableSerializer(_ConfirmIdentitySerializer):
    """Serializer for disabling 2FA"""


class TwoFactorStatusSerializer(serializers.ModelSerializer):
    """Serializer for 2FA status"""
    has_password = serializers.SerializerMethodField(
        help_text="False for accounts created with Google/Facebook/Apple; confirm changes with a code instead."
    )

    backup_codes_remaining = serializers.SerializerMethodField()

    class Meta:
        model = User
        fields = ['two_factor_enabled', 'has_password', 'backup_codes_remaining']
        read_only_fields = ['two_factor_enabled']

    def get_has_password(self, obj) -> bool:
        return obj.has_usable_password()

    def get_backup_codes_remaining(self, obj) -> int:
        return len(obj.backup_codes or []) if obj.two_factor_enabled else 0


class BackupCodesRegenerateSerializer(_ConfirmIdentitySerializer):
    """Serializer for regenerating backup codes"""


class BackupCodeVerifySerializer(serializers.Serializer):
    """Serializer for verifying backup code during login"""
    backup_code = serializers.CharField(
        required=True,
        help_text="One of your backup codes"
    )
    email = serializers.EmailField(required=True)
    password = serializers.CharField(write_only=True, required=True)


class LoginWith2FASerializer(serializers.Serializer):
    """
    Second sign-in step. Identify the account with the `challenge` returned by
    password or social login (preferred), or with email + password.
    """
    challenge = serializers.CharField(required=False, help_text="Challenge from the first sign-in step")
    email = serializers.EmailField(required=False)
    password = serializers.CharField(write_only=True, required=False)
    token = serializers.CharField(
        max_length=16,
        required=False,
        allow_blank=True,
        help_text="6-digit TOTP code (if 2FA enabled)"
    )
    backup_code = serializers.CharField(
        required=False,
        allow_blank=True,
        help_text="Backup code (alternative to TOTP)"
    )

    def validate_token(self, value):
        """Accept '123 456' etc. but require six digits."""
        digits = ''.join(ch for ch in (value or '') if ch.isdigit())
        if value and len(digits) != 6:
            raise serializers.ValidationError("Enter the 6-digit code from your authenticator app.")
        return digits

    def validate(self, attrs):
        if not attrs.get('challenge') and not (attrs.get('email') and attrs.get('password')):
            raise serializers.ValidationError(
                "Your sign-in session has expired. Please sign in again."
            )
        return attrs
