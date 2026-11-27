#!/bin/bash
# Certbot deploy hook: copies the Let's Encrypt certificate for
# www.hydromatic.net to where Tomcat can read it, then restarts Tomcat.
#
# Install as root:
#   install -m 755 tomcat-cert-deploy.sh \
#     /etc/letsencrypt/renewal-hooks/deploy/tomcat-cert-deploy.sh
#
# Certbot runs it after every successful renewal, with RENEWED_LINEAGE
# set to the certificate's directory, e.g.
# /etc/letsencrypt/live/www.hydromatic.net. To run it by hand after
# the first certbot run:
#   sudo RENEWED_LINEAGE=/etc/letsencrypt/live/www.hydromatic.net \
#     /etc/letsencrypt/renewal-hooks/deploy/tomcat-cert-deploy.sh

set -euo pipefail

LINEAGE=/etc/letsencrypt/live/www.hydromatic.net
DEST=/etc/tomcat10/tls

# Ignore renewals of any other certificate on this machine.
if [ "${RENEWED_LINEAGE:-}" != "$LINEAGE" ]; then
  exit 0
fi

# Tomcat runs as user tomcat and can't read /etc/letsencrypt, where
# the private key is root-only. Give it group-readable copies.
install -d -o root -g tomcat -m 750 "$DEST"
install -o root -g tomcat -m 644 "$LINEAGE/cert.pem"    "$DEST/cert.pem"
install -o root -g tomcat -m 644 "$LINEAGE/chain.pem"   "$DEST/chain.pem"
install -o root -g tomcat -m 640 "$LINEAGE/privkey.pem" "$DEST/privkey.pem"

# Tomcat reads the certificate only at startup.
systemctl restart tomcat10

# End tomcat-cert-deploy.sh
