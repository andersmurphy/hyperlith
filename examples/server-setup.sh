#!/usr/bin/env bash
set -x
set -e

# Dependencies
apt-get update
apt-get upgrade -y
apt-get install -y openjdk-26-jre-headless ufw

# App user (you cannot login as this user)
useradd -r -m -d /home/app -s /usr/sbin/nologin app

# Systemd service
cat > /etc/systemd/system/app.service << EOD
[Unit]
Description=app
StartLimitIntervalSec=500
StartLimitBurst=5
ConditionPathExists=/home/app/app.jar

[Service]
User=app
Restart=on-failure
RestartSec=5s
AmbientCapabilities=CAP_NET_BIND_SERVICE
CapabilityBoundingSet=CAP_NET_BIND_SERVICE
WorkingDirectory=/home/app
StateDirectory=app
StateDirectoryMode=0750
ReadWritePaths=/home/app
ExecStart=/usr/bin/java \
  -Duser.timezone=UTC \
  -Dclojure.server.repl="{:port 5555 :accept clojure.core.server/repl}" \
  -XX:+UseZGC -XX:+UseCompactObjectHeaders \
  -jar app.jar prod

[Install]
WantedBy=multi-user.target
EOD
systemctl daemon-reload
systemctl enable app.service

# Firewall
ufw default deny incoming
ufw default allow outgoing
ufw allow OpenSSH
ufw allow 80/tcp
ufw allow 443/tcp
ufw --force enable

# ssh config
cat > /etc/ssh/sshd_config.d/00-hardening.conf <<'EOD'
PasswordAuthentication no
KbdInteractiveAuthentication no
PubkeyAuthentication yes
AuthorizedKeysFile .ssh/authorized_keys
EOD

sshd -t && systemctl reload ssh
