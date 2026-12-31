---
name: emqx-enterprise-installer
description: Guide installation and first-run verification of self-managed EMQX Enterprise on Linux with DEB or RPM packages, or in Docker. Use for package selection, startup configuration, licensing, and installation troubleshooting.
---

# EMQX Enterprise Installer

Establish the requested EMQX patch version, OS release, CPU architecture, installation method, and whether this is a new node or an existing deployment. For a cluster, identify the node names, private network, and license before starting additional nodes.

## Find the documentation for the requested version

Set the documentation root to `https://docs.emqx.com/en/emqx/v<Major.Minor>/`. Substitute the first two components of the requested version for `<Major.Minor>` and keep the full patch version for the package or image tag. For example, an install of `6.3.3` uses `v6.3/` for documentation and `6.3.3` for the image tag.

Resolve the Markdown paths below against that root, starting with `get-started/deploy/install-enterprise.md`. If a path has moved, use the same release's `llms.txt` index to find the guide. Check which features the requested patch supports before using an example.

## Install a Linux package

Check the supported operating systems, ports, and file locations (`get-started/deploy/install.md`). Match the host distribution, OS release, and CPU architecture to an available build of the requested patch. Check the host's UTF-8 locale and systemd service availability.

- **Signed package repository.** Follow the signed repository instructions for the host on the [global mirror](https://packages.emqx.io/repo/) or the [mainland China mirror](https://packages.emqx.cn/repo/). Use the same mirror for the signing key and the repository. Select the published repository for the requested major version (`emqx-enterprise-v<Major>`). Enable one major repository at a time. The package name is `emqx-enterprise`. For APT, match the distribution codename and use the repository's `signed-by` keyring. For RPM, match the OS path (for example, `el/9` or `amzn/2023`) and architecture, and keep both `gpgcheck=1` and `repo_gpgcheck=1`.
- **Select the patch.** Use `apt-cache madison emqx-enterprise` or `dnf --showduplicates list emqx-enterprise` to find the requested build. Install it with `sudo apt-get install "emqx-enterprise=$DEB_VERSION"` or `sudo dnf install "emqx-enterprise-$RPM_VERSION_RELEASE"`, setting the variable to the exact version from the listing. An unversioned install can select a different minor release from the same major repository.
- **Direct download.** For an individual package, follow the Debian (`get-started/deploy/install-debian.md`), Ubuntu (`get-started/deploy/install-ubuntu.md`), or RHEL-compatible (`get-started/deploy/install-rhel.md`) instructions. Select the matching patch, distribution release, and CPU architecture on the official download page. Verify the published checksum when available.

For a new node, apply the first-start settings below before starting the service. Package installs use `/etc/emqx` for configuration, `/var/lib/emqx` for data, and `/var/log/emqx` for logs. Confirm the installed paths in the selected release's guide before reusing a Docker path on a package installation.

## Configure a new node before first start

Security profiles were introduced in 6.3. For a release that supports them, check the available profiles and their defaults in `guides/access-control/security-profile.md`. To select `hardened` for a new package installation, set `EMQX_SECURITY_PROFILE=hardened` in `/etc/emqx/emqx.env`. For Docker, pass the same variable at container creation. Use the same profile across the cluster. Review the profile's behavior changes before switching an existing node.

Provision two distinct secrets locally through the operator's secret manager. Use a high-entropy cookie shared by all cluster members and a strong initial Dashboard password. Ensure the EMQX process can read the files. EMQX added file-backed node cookies in 6.3.0. If the selected release documents file references for both fields, configure them in `/etc/emqx/emqx.conf` as shown below. On older releases, provision the credentials in a permission-restricted configuration file using the syntax for that release.

```hocon
node.cookie = "file:///run/secrets/emqx-cookie"
dashboard.default_password = "file:///run/secrets/emqx-dashboard-password"
```

The node reads its cookie at boot. The Dashboard uses `dashboard.default_password` only when it creates the initial admin account. For an existing admin, use the Dashboard or the password reset procedure (`get-started/faq.md#how-to-reset-the-dashboard-login-password-if-i-forget-it`). Coordinate cookie rotation across existing cluster members. See `guides/configuration/secret-from-file.md` for supported fields.

On a package installation, start and inspect the service:

```sh
sudo systemctl start emqx
sudo systemctl status emqx
sudo emqx ctl status
```

Under `hardened`, port-only MQTT and Dashboard HTTP listeners on a package installation default to loopback. Configure the intended interface and firewall before connecting remote clients. Keep administration and inter-node traffic on trusted networks.

## Run a Docker node

Use the official Docker guide (`get-started/deploy/install-docker.md`) for the requested release. The local single-node example uses the hardened profile and file-backed secrets. Confirm that the selected image supports both, or use the startup settings in its Docker guide. Set `EMQX_VERSION` to the exact published tag and place the two secret files in `./secrets/`. Save the following as `./emqx.conf`. The mount replaces the image's configuration file, so specify the data directory explicitly.

```hocon
node.data_dir = "/opt/emqx/data"
node.cookie = "file:///run/secrets/emqx-cookie"
dashboard.default_password = "file:///run/secrets/emqx-dashboard-password"
```

Make the mounted files readable by the EMQX user in the selected image. This example publishes MQTT and the Dashboard on host loopback and retains broker data and crash dumps in named volumes:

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
- Check the listener bind address in the selected image. Published ports must reach a listener on the container's network interface. Restrict the **host** address in each port mapping. Container loopback is private to the container.
- For a Compose test cluster, follow the Docker guide's static discovery example. Assign unique node names, matching network aliases, the same seed list and cookie, and separate persistent storage per node. Use the cluster creation guide (`guides/cluster/create-cluster.md`) for a production deployment.
- If the chosen image omits a package manager, build and validate a custom image for any additional runtime dependencies.

## Check the license and verify the installation

Check `get-started/deploy/license.md` for the license included with the selected release, permitted uses, and clustering requirements. If the deployment needs a commercial or trial license, install the key through **System → License** in the Dashboard or configure `license.key` with a protected file reference and run `emqx ctl license reload`.

1. Run `emqx ctl status`, `emqx ctl listeners`, and `emqx ctl license info`. For the Docker example, prefix each command with `docker exec emqx`. For a cluster, run `emqx ctl cluster status` and confirm the expected node names.
2. Open the Dashboard from the management network (the Docker example uses `http://127.0.0.1:18083`) and sign in with the initialized account.
3. Under `hardened`, MQTT clients are denied when no authenticator is enabled. Configure an authenticator (`guides/access-control/authn/authn.md`) and topic permissions (`guides/access-control/authz/authz.md`). Use two authenticated MQTT clients to subscribe and publish on an allowed test topic and confirm delivery.
4. Before exposing production listeners, verify TLS, authentication, topic permissions, and firewall rules against the security checklist (`guides/access-control/security-checklist.md`). Keep cluster ports private using the cluster port mapping (`guides/cluster/security.md#port-mapping`).

If startup fails, inspect `journalctl -u emqx` or `docker logs emqx` for secret-file permissions, a rejected cookie, or a port conflict. If a running node is unreachable, check the listener bind, host port mapping, and firewall. If MQTT connects but messages do not arrive, check the publish and subscribe permissions for both clients.
