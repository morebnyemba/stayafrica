#!/usr/bin/env bash
# Copies the Let's Encrypt cert for mail.stayafrica.app (renewed by the
# stayafrica_certbot container) into mailcow and reloads Postfix/Dovecot/nginx
# when it changed. Runs daily from /etc/cron.d/mailcow-certs.
set -euo pipefail
APP_DIR=/root/StayAfrica
MAILCOW_DIR=/opt/mailcow-dockerized
LIVE="$APP_DIR/nginx/certbot/conf/live/mail.stayafrica.app"
DEST="$MAILCOW_DIR/data/assets/ssl"

[ -f "$LIVE/fullchain.pem" ] || { echo "no cert yet at $LIVE"; exit 0; }

if cmp -s "$LIVE/fullchain.pem" "$DEST/cert.pem" && cmp -s "$LIVE/privkey.pem" "$DEST/key.pem"; then
    exit 0
fi

install -m 644 "$(readlink -f "$LIVE/fullchain.pem")" "$DEST/cert.pem"
install -m 600 "$(readlink -f "$LIVE/privkey.pem")" "$DEST/key.pem"
cd "$MAILCOW_DIR"
docker compose restart postfix-mailcow dovecot-mailcow nginx-mailcow
docker exec stayafrica_nginx nginx -s reload || true
echo "$(date -Is) mailcow certificate updated"
