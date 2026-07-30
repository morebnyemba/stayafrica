#!/bin/bash
set -euo pipefail

# SSL Certificate Setup Script for StayAfrica domains
#
# Uses the webroot authenticator (NOT --standalone). This matters: certbot
# records the authenticator it used in /etc/letsencrypt/renewal/<cert>.conf and
# replays it on every `certbot renew`. With --standalone, renewal needs to bind
# port 80 — which nginx already owns, and which the certbot container does not
# even publish — so every unattended renewal fails silently and the certs expire.
# With webroot, renewal writes the challenge into the shared ./nginx/certbot/www
# volume that nginx serves at /.well-known/acme-challenge/, and needs no ports.

COMPOSE_FILE="${COMPOSE_FILE:-docker-compose.prod.yml}"
CERTBOT_EMAIL="${CERTBOT_EMAIL:-mnyemba123@gmail.com}"

echo "Step 1: Create SSL directories"
echo "==============================="
mkdir -p nginx/certbot/conf
mkdir -p nginx/certbot/www

echo ""
echo "Step 2: Ensure nginx is up (it serves the ACME challenge on port 80)"
echo "====================================================================="
docker compose -f "$COMPOSE_FILE" up -d nginx

# nginx needs a moment to bind :80 before the ACME server probes it.
sleep 5

echo ""
echo "Step 3: Obtain SSL certificates (webroot mode)"
echo "==============================================="

# Frontend domain (and www)
docker compose -f "$COMPOSE_FILE" run --rm --entrypoint certbot certbot certonly \
    --webroot \
    --webroot-path /var/www/certbot \
    --cert-name stayafrica.app \
    --email "$CERTBOT_EMAIL" \
    --agree-tos \
    --no-eff-email \
    --non-interactive \
    -d stayafrica.app -d www.stayafrica.app

# API domain
docker compose -f "$COMPOSE_FILE" run --rm --entrypoint certbot certbot certonly \
    --webroot \
    --webroot-path /var/www/certbot \
    --cert-name api.stayafrica.app \
    --email "$CERTBOT_EMAIL" \
    --agree-tos \
    --no-eff-email \
    --non-interactive \
    -d api.stayafrica.app

echo ""
echo "Step 4: Verify certificates were created"
echo "========================================="
ls -la nginx/certbot/conf/live/
docker compose -f "$COMPOSE_FILE" run --rm --entrypoint certbot certbot certificates

echo ""
echo "Step 5: Start all services and reload nginx"
echo "==========================================="
docker compose -f "$COMPOSE_FILE" up -d
docker compose -f "$COMPOSE_FILE" exec nginx nginx -s reload

echo ""
echo "✅ SSL certificates installed!"
echo "Your sites are now accessible at:"
echo "  - https://stayafrica.app (Frontend)"
echo "  - https://api.stayafrica.app (Backend API)"
echo ""
echo "Renewals run unattended in the certbot container (every 12h)."
echo "Verify renewal actually works with: ./check-ssl.sh"
