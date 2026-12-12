#!/usr/bin/env bash
# Cron helper (every 10 min): once mail/autodiscover/autoconfig.stayafrica.app
# resolve to this server, run enable-mailcow-ssl.sh, then remove itself.
set -euo pipefail
APP_DIR=/root/StayAfrica
IP=$(curl -4 -s --max-time 10 https://ifconfig.me || true)
[ -n "$IP" ] || exit 0
for h in mail autodiscover autoconfig; do
    r=$(dig +short A "$h.stayafrica.app" @1.1.1.1 | tail -1)
    [ "$r" = "$IP" ] || exit 0
done
bash "$APP_DIR/mailcow/enable-mailcow-ssl.sh" && rm -f /etc/cron.d/mailcow-auto-ssl
