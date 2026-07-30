#!/bin/bash
set -uo pipefail

# Verifies the live certificates for every StayAfrica domain and warns before
# they expire. Run it from cron/CI so a stalled renewal surfaces as an alert
# instead of as a browser-wide ERR_CERT_DATE_INVALID.
#
# Exit codes: 0 = all good, 1 = a cert is expired or expires within WARN_DAYS.

DOMAINS="${DOMAINS:-stayafrica.app www.stayafrica.app api.stayafrica.app}"
WARN_DAYS="${WARN_DAYS:-21}"

status=0
now_epoch=$(date +%s)

for domain in $DOMAINS; do
    not_after=$(echo \
        | timeout 15 openssl s_client -servername "$domain" -connect "${domain}:443" 2>/dev/null \
        | openssl x509 -noout -enddate 2>/dev/null \
        | cut -d= -f2)

    if [ -z "$not_after" ]; then
        printf '❌ %-24s could not read certificate (host down or TLS failure)\n' "$domain"
        status=1
        continue
    fi

    expiry_epoch=$(date -d "$not_after" +%s 2>/dev/null) || {
        printf '❌ %-24s unparseable expiry: %s\n' "$domain" "$not_after"
        status=1
        continue
    }
    days_left=$(( (expiry_epoch - now_epoch) / 86400 ))

    if [ "$days_left" -lt 0 ]; then
        printf '❌ %-24s EXPIRED %s days ago (%s)\n' "$domain" "$(( -days_left ))" "$not_after"
        status=1
    elif [ "$days_left" -lt "$WARN_DAYS" ]; then
        printf '⚠️  %-24s expires in %s days (%s)\n' "$domain" "$days_left" "$not_after"
        status=1
    else
        printf '✅ %-24s valid for %s more days (%s)\n' "$domain" "$days_left" "$not_after"
    fi
done

exit $status
