#!/usr/bin/env bash
# One-time step, run AFTER the DNS records point mail/autodiscover/autoconfig
# at this server (DNS-only / grey cloud in Cloudflare):
#   1. obtains a Let's Encrypt cert through the existing certbot + nginx webroot
#   2. enables the mail.stayafrica.app vhost in the StayAfrica nginx
#   3. installs the cert into mailcow (SMTP/IMAP TLS) and a daily sync cron
set -euo pipefail
APP_DIR=/root/StayAfrica
cd "$APP_DIR"

docker compose -f docker-compose.prod.yml run --rm --entrypoint certbot certbot \
    certonly --webroot -w /var/www/certbot --non-interactive --agree-tos \
    --register-unsafely-without-email --keep-until-expiring \
    --cert-name mail.stayafrica.app \
    -d mail.stayafrica.app -d autodiscover.stayafrica.app -d autoconfig.stayafrica.app

cp mailcow/mailcow-vhost.conf nginx/extra/mailcow.conf
docker exec stayafrica_nginx nginx -t
docker exec stayafrica_nginx nginx -s reload

bash mailcow/sync-mailcow-certs.sh
cat > /etc/cron.d/mailcow-certs <<CRON
17 4 * * * root bash $APP_DIR/mailcow/sync-mailcow-certs.sh >> /var/log/mailcow-certs.log 2>&1
CRON
echo "mail.stayafrica.app is live with a valid certificate."
