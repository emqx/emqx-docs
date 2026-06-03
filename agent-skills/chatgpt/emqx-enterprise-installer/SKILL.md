---
name: emqx-enterprise-installer
description: Guide installation and first-run verification of self-managed EMQX Enterprise on Linux with DEB or RPM packages, or in Docker. Use for package selection, startup configuration, licensing, and installation troubleshooting.
---

# EMQX Enterprise Installer

Establish the requested EMQX patch version, OS release, CPU architecture, installation method, and whether this is a new node or an existing deployment. For a cluster, identify the node names, private network, and license before starting additional nodes.

Start with the [EMQX 6.3 installation overview](https://docs.emqx.com/en/emqx/v6.3/get-started/deploy/install-enterprise.md). Follow the Markdown guide for the selected platform. For another release line, find the corresponding pages in that version's documentation and verify the package or image tag for the requested patch. Paths and startup defaults vary between releases.

## Install a Linux package

Check the [supported operating systems, ports, and file locations](https://docs.emqx.com/en/emqx/v6.3/get-started/deploy/install.md). The 6.3 Linux packages cover Ubuntu 22.04 and 24.04, Debian 11 through 13, Rocky Linux 8 through 10 (RHEL-compatible), and Amazon Linux 2023 on x86_64 and arm64. Check the host's UTF-8 locale and systemd service availability.

- **Signed package repository.** Follow the manual setup for the host on the [EMQX package repository](https://repo.emqx.works/). For 6.x, enable only `emqx-enterprise-v6`. The package name is `emqx-enterprise`. For APT, match the distribution codename and use the repository's `signed-by` keyring. For RPM, match the OS path (for example, `el/9` or `amzn/2023`) and architecture, and keep both `gpgcheck=1` and `repo_gpgcheck=1`.
- **Select the patch.** Use `apt-cache madison emqx-enterprise` or `dnf --showduplicates list emqx-enterprise` to find the requested build. Install it with `sudo apt-get install "emqx-enterprise=$DEB_VERSION"` or `sudo dnf install "emqx-enterprise-$RPM_VERSION_RELEASE"`, setting the variable to the exact version from the listing. An unversioned install can select a different minor release from the same major repository.
- **Direct download.** For an individual package, follow the [Debian](https://docs.emqx.com/en/emqx/v6.3/get-started/deploy/install-debian.md), [Ubuntu](https://docs.emqx.com/en/emqx/v6.3/get-started/deploy/install-ubuntu.md), or [RHEL-compatible](https://docs.emqx.com/en/emqx/v6.3/get-started/deploy/install-rhel.md) instructions. Select the matching patch, distribution release, and CPU architecture on the official download page. Verify the published checksum when available.

For a new node, apply the first-start settings below before starting the service. Package installs use `/etc/emqx` for configuration, `/var/lib/emqx` for data, and `/var/log/emqx` for logs. Since 6.3.0 the package also provides `/opt/emqx` symlinks to these standard paths.

## Configure a new node before first start

Use the [hardened security profile](https://docs.emqx.com/en/emqx/v6.3/guides/access-control/security-profile.md) for a new 6.3 deployment. The default is `legacy`. For packages, set `EMQX_SECURITY_PROFILE=hardened` in `/etc/emqx/emqx.env`. For Docker, pass it at container creation. Use the same profile across the cluster. Review the profile's behavior changes before switching an existing node.

Provision two distinct secrets locally through the operator's secret manager. Use a high-entropy cookie shared by all cluster members and a strong initial Dashboard password. Ensure the EMQX process can read the files. For packages, set these paths in `/etc/emqx/emqx.conf`:

```hocon
node.cookie = "file:///run/secrets/emqx-cookie"
dashboard.default_password = "file:///run/secrets/emqx-dashboard-password"
```

The node reads its cookie at boot. The Dashboard uses `dashboard.default_password` only when it creates the initial admin account. For an existing admin, use the Dashboard or the [password reset procedure](https://docs.emqx.com/en/emqx/v6.3/get-started/faq.md#how-to-reset-the-dashboard-login-password-if-i-forget-it). Coordinate cookie rotation across existing cluster members. See [loading secrets from files](https://docs.emqx.com/en/emqx/v6.3/guides/configuration/secret-from-file.md).

On a package installation, start and inspect the service:

```sh
sudo systemctl start emqx
sudo systemctl status emqx
sudo emqx ctl status
```

Under `hardened`, port-only MQTT and Dashboard HTTP listeners on a package installation default to loopback. Configure the intended interface and firewall before connecting remote clients. Keep administration and inter-node traffic on trusted networks.

## Run a Docker node

Use the [official Docker guide](https://docs.emqx.com/en/emqx/v6.3/get-started/deploy/install-docker.md) for the requested release. For a local single node, set `EMQX_VERSION` to the exact published tag and place the two secret files in `./secrets/`. Save the following as `./emqx.conf`. The mount replaces the image's configuration file, so specify the data directory explicitly.

```hocon
node.data_dir = "/opt/emqx/data"
node.cookie = "file:///run/secrets/emqx-cookie"
dashboard.default_password = "file:///run/secrets/emqx-dashboard-password"
```

Make the mounted files readable by the container's EMQX user (UID 1000). This example publishes MQTT and the Dashboard on host loopback and retains broker data and crash dumps in named volumes:

```sh
docker run -d --name emqx \
  --hostname node1.emqx.local \
  -e EMQX_NODE_NAME=emqx@node1.emqx.local \
  -e EMQX_SECURITY_PROFILE=hardened \
  --mount "type=bind,src=$PWD/emqx.conf,dst=/opt/emqx/etc/emqx.conf,readonly" \
  --mount "type=bind,src=$PWD/secrets,dst=/run/secrets,readonly" \
  -v emqx-data:/opt/emqx/data -v emqx-log:/opt/emqx/log \
  -p 127.0.0.1:1883:1883 -p 127.0.0.1:18083:18083 \
  "emqx/emqx-enterprise:${EMQX_VERSION:?set the exact EMQX version}"
```

- Keep the same node name and data volume when replacing the container. EMQX stores its database under `data/mnesia/<node_name>`. Use a resolvable FQDN or IP address for each cluster member.
- The official image sets `EMQX_NODE__DEFAULT_LISTENER_ADDRESS=all` by default so published ports can reach listeners inside the container. Restrict the **host** address in each port mapping. Container loopback is private to the container.
- For a Compose test cluster, follow the Docker guide's static discovery example. Assign unique node names, matching network aliases, the same seed list and cookie, and separate persistent storage per node. Use the [cluster creation guide](https://docs.emqx.com/en/emqx/v6.3/guides/cluster/create-cluster.md) for a production deployment.
- Official images from 6.3.1 use Docker Hardened Debian 13 and omit package managers. Build a custom image if the deployment needs additional dependencies.

## Check the license and verify the installation

The included Community License supports a single node with limited commercial use. For a production cluster or full commercial use, obtain a Commercial License. For a cluster evaluation, use a valid Trial License. Install the key through **System → License** in the Dashboard or configure `license.key` with a protected file reference and run `emqx ctl license reload`. See [license management and trial terms](https://docs.emqx.com/en/emqx/v6.3/get-started/deploy/license.md).

1. Run `emqx ctl status`, `emqx ctl listeners`, and `emqx ctl license info`. For the Docker example, prefix each command with `docker exec emqx`. For a cluster, run `emqx ctl cluster status` and confirm the expected node names.
2. Open the Dashboard from the management network (the Docker example uses `http://127.0.0.1:18083`) and sign in with the initialized account.
3. Under `hardened`, MQTT clients are denied when no authenticator is enabled. Configure an [authenticator](https://docs.emqx.com/en/emqx/v6.3/guides/access-control/authn/authn.md) and [topic permissions](https://docs.emqx.com/en/emqx/v6.3/guides/access-control/authz/authz.md). Use two authenticated MQTT clients to subscribe and publish on an allowed test topic and confirm delivery.
4. Before exposing production listeners, verify TLS, authentication, topic permissions, and firewall rules against the [security checklist](https://docs.emqx.com/en/emqx/v6.3/guides/access-control/security-checklist.md). Keep cluster ports private using the [cluster port mapping](https://docs.emqx.com/en/emqx/v6.3/guides/cluster/security.md#port-mapping).

If startup fails, inspect `journalctl -u emqx` or `docker logs emqx` for secret-file permissions, a rejected cookie, or a port conflict. If a running node is unreachable, check the listener bind, host port mapping, and firewall. If MQTT connects but messages do not arrive, check the publish and subscribe permissions for both clients.
