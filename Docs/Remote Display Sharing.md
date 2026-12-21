# Remote Display Sharing

LCD Smartie can share its fully rendered LCD display with another instance on the same computer or another PC. The receiving instance uses its own configured display driver and LCD dimensions.

## Quick setup

1. On the source, open Setup > Remote Data > Remote display sharing.
2. Select **Share my display**. Set a recognizable source name. For two instances on the same PC, enable **This computer only**. For two PCs, leave that option clear. Press Apply.
3. When Sharing appears, click **Copy connection code**.
4. On the receiver, select **Receive remote display** and press Apply. The available sources list updates automatically. Paste the source code into the system clipboard on this computer and click **Paste connection code**, then Apply again.
5. The receiver connects automatically. Its display mirrors the source. It automatically reconnects after network outages. To return to local operation, choose Disabled and Apply. Enable **Show local screens if disconnected** for automatic local fallback.

For two PCs, transfer the connection code through a trusted channel. The code contains a secret that grants read access to the shared display. Anyone possessing it can pair. The source certificate and token are generated automatically; the connection is always encrypted. Pairing is saved per INI and Windows user using Windows DPAPI in the local application data profile. Moving to a different INI path or Windows user requires pairing again.

## Connection code lifetime

The code has no scheduled expiry. The source certificate and random secret are retained for the same Windows account and absolute INI path. Closing and reopening Smartie, disabling/re-enabling sharing or adjusting the source name do not revoke pairing. The code includes the port and current IPv4 addresses; discovery matches the trusted source fingerprint and follows changing addresses or ports. When discovery is unavailable, copy a fresh code if the source endpoint changes. Moving or renaming the INI, running under a different Windows user, or losing the protected identity can produce a new source identity and require pairing again.

Choose **Renew code** on the active source to revoke its old secret and disconnect all receivers. Copy the replacement code and paste it at each receiver. The certificate is retained, so discovery still recognizes the source. Credentials are stored outside the INI in the Windows user's local application data and protected by DPAPI. An INI backup by itself does not contain the pairing secret.

The Sending and Receiving LEDs in Remote Data and Tools are gray when inactive, blue when listening or waiting, green during recent frame traffic and red for connection errors. Frame counters include heartbeat frames, and restart when the worker restarts. Hover for payload bytes and last-frame age. The Tools report includes only connection status and counters, without pairing secrets.

Display dimensions remain independently configurable. Choose the same dimensions for a complete match. If the receiver is smaller, it shows the top-left portion; larger displays are padded with spaces. The receiver applies complete character frames, all eight glyph definitions, backlight, and source theme/screen indication. Local screen actions are paused while mirroring, and resume when local fallback is active.

## Windows Firewall

Same-computer testing uses loopback. For LAN sharing, allow the included RemoteDisplay\SmartieRemoteDisplay.exe application on the trusted Private network.

- Source: incoming TCP on the configured listen port, 6089 by default.
- Receiver: incoming UDP 6090 for discovery. The source advertises on IPv4 multicast group 239.255.60.88.
- If discovery is blocked by firewall, VPN, network segmentation or Wi-Fi isolation, the pairing code still supplies the source addresses directly. Network connectivity to the TCP port is required.
- The program does not create firewall rules, change network profiles or request administrator privileges. Managed networks may require an administrator to allow traffic.

To create narrowly scoped rules manually, open an elevated PowerShell on the appropriate computer and set the actual portable installation path:

```powershell
$helper = 'C:\LCDSmartie\RemoteDisplay\SmartieRemoteDisplay.exe'
# Source PC, adjust the port if necessary:
New-NetFirewallRule -DisplayName 'LCD Smartie display sharing' -Direction Inbound -Action Allow -Program $helper -Protocol TCP -LocalPort 6089 -Profile Private -RemoteAddress LocalSubnet
# Receiver PC:
New-NetFirewallRule -DisplayName 'LCD Smartie display discovery' -Direction Inbound -Action Allow -Program $helper -Protocol UDP -LocalPort 6090 -Profile Private -RemoteAddress LocalSubnet
```

[Microsoft Windows Firewall command reference](https://learn.microsoft.com/en-us/powershell/module/netsecurity/new-netfirewallrule)

## Installation and development

Keep the RemoteDisplay folder beside LCDSmartie.exe. SmartieRemoteDisplay.exe is a self-contained win-x64 .NET 10 worker, including its runtime. No additional OpenSSL files or runtime installation are required for modern display sharing. The worker starts only for an active sharing or receiver role and exits with its parent instance. The existing legacy $Sender command and listener remain available in Legacy $Sender settings, using a separate port (default 6088) and the original optional SSL dependencies.

Build the helper with BuildRemoteDisplay.ps1, then compile LCD Smartie and publish the numbered build. The helper is included by PublishBuild.ps1.

The worker uses a private shared-memory snapshot with sequence counters, fixed-size versioned display frames (32 rows x 100 character bytes, 64 glyph bytes, dimensions, theme/screen and backlight), TLS with certificate fingerprint verification and a random 256-bit pairing secret, bounded connection and read timeouts, periodic frame heartbeats, and bounded connection count. Network I/O is outside the Smartie UI thread. The receiver renders the character bytes directly rather than evaluating commands. Discovery advertises only the source name, address, port and public fingerprint.
