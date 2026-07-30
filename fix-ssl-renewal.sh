#!/bin/bash
set -euo pipefail

# One-shot repair for certificates that were originally issued with
# --standalone and therefore never renewed.
#
# Background: `certbot renew` replays whatever authenticator is recorded in
# /etc/letsencrypt/renewal/<cert>.conf. Certs issued by the old setup-ssl.sh
# have `authenticator = standalone`, which tries to bind port 80. nginx owns
# port 80 and the certbot container publishes no ports, so every renewal in
# the 12h loop failed and the certs silently expired.
#
# This script re-issues each lineage with --webroot, which rewrites the
# renewal config in place. After running it once, unattended renewal works.

COMPOSE_FILE="${COMPOSE_FILE:-docker-compose.prod.yml}"
CERTBOT_EMAIL="${CERTBOT_EMAIL:-mnyemba123@gmail.com}"

certbot_run() {
    docker compose -f "$COMPOSE_FILE" run --rm --entrypoint certbot certbot "$@"
}

echo "Current certificate state"
echo "========================="
certbot_run certificates || true

echo ""
echo "Checking the ACME challenge path is reachable"
echo "=============================================="
# nginx must be serving /.well-known/acme-challenge/ on port 80 WITHOUT
# redirecting to https, or the webroot challenge cannot be validated.
for domain in stayafrica.app api.stayafrica.app; do
    code=$(curl -s -o /dev/null -w '%{http_code}' \
        "http://${domain}/.well-known/acme-challenge/preflight-probe" || echo 000)
    if [ "$code" = "301" ] || [ "$code" = "302" ]; then
        echo "❌ ${domain}: challenge path returns $code (redirecting to https)."
        echo "   nginx must serve /.well-known/acme-challenge/ on port 80 directly."
        exit 1
    fi
    echo "✅ ${domain}: challenge path reachable (HTTP $code, 404 is expected here)"
done

echo ""
echo "Re-issuing certificates with the webroot authenticator"
echo "======================================================="

certbot_run certonly \
    --webroot \
    --webroot-path /var/www/certbot \
    --cert-name stayafrica.app \
    --email "$CERTBOT_EMAIL" \
    --agree-tos \
    --no-eff-email \
    --non-interactive \
    --force-renewal \
    -d stayafrica.app -d www.stayafrica.app

certbot_run certonly \
    --webroot \
    --webroot-path /var/www/certbot \
    --cert-name api.stayafrica.app \
    --email "$CERTBOT_EMAIL" \
    --agree-tos \
    --no-eff-email \
    --non-interactive \
    --force-renewal \
    -d api.stayafrica.app

echo ""
echo "Confirming the renewal configs now use webroot"
echo "==============================================="
grep -H '^authenticator' nginx/certbot/conf/renewal/*.conf || true

echo ""
echo "Dry-running unattended renewal (this is the check that used to fail)"
echo "====================================================================="
certbot_run renew --dry-run

echo ""
echo "Reloading nginx to pick up the new certificates"
echo "================================================"
docker compose -f "$COMPOSE_FILE" exec nginx nginx -s reload

echo ""
echo "✅ Done. Verify with: ./check-ssl.sh"
