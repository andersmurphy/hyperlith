# Server setup and management

## Add a record to DNS

Add an A record @ which points to the IPV4 address of the VPS. For IPV6 add a AAAA record @ which points to the IPV6 address of the VPS.

## Initial server setup

Move the setup script to the server:

```bash
scp server-setup.sh root@checkboxes.andersmurphy.com:
```

ssh into server as root:

```bash
ssh root@checkboxes.andersmurphy.com
```

run bash script:

```bash
bash server-setup.sh
```

follow instructions.

## Useful systemd commands

Check status of service.

```bash
systemctl status app.service
```

Restart service manually:

```bash
systemctl restart app.service
```

View app logs:

```bash
journalctl -u app --since "30 minutes ago"
```

View overruns:

```bash
journalctl -u app --since "5 minutes ago" | grep -A 1 "WARNING: tick overrun"
```
