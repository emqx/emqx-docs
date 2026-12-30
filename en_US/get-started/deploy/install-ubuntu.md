# Install EMQX on Ubuntu

This page guides you on installing and starting EMQX on the Ubuntu system.

Supported versions:

- Ubuntu 26.04 (EMQX 6.3.4 and later)
- Ubuntu 24.04
- Ubuntu 22.04

::: tip
Starting from EMQX 6.3.0, installing EMQX through APT or from a DEB package provides the same `/opt/emqx/...` paths as the Docker image. For the path mappings, see [Files and Directories](./install.md#files-and-directories).
:::

## Install with APT Package Manager

Use the signed v6 repository to install and update EMQX Enterprise with APT. Enable only one EMQX major version at a time. If EMQX is already installed, follow the [upgrade instructions](./rolling-upgrades.md).

1. Install the tools to download and import the signing key.

   ```bash
   sudo apt-get update
   sudo apt-get install -y ca-certificates curl gpg
   ```

2. Save the public key in a dedicated APT keyring.

   ```bash
   sudo install -d -m 0755 /etc/apt/keyrings
   curl -fsSL https://packages.emqx.io/repo/gpg.key | sudo gpg --dearmor --yes -o /etc/apt/keyrings/emqx-enterprise-keyring.gpg
   sudo chmod 0644 /etc/apt/keyrings/emqx-enterprise-keyring.gpg
   ```

3. Add the v6 repository. APT uses the distribution codename from `/etc/os-release`. The `signed-by` option specifies the key for this repository.

   ```bash
   . /etc/os-release
   echo "deb [signed-by=/etc/apt/keyrings/emqx-enterprise-keyring.gpg] https://packages.emqx.io/repo/apt/emqx-enterprise-v6 $VERSION_CODENAME main" | sudo tee /etc/apt/sources.list.d/emqx-enterprise-v6.list
   ```

4. Refresh the package list and install EMQX Enterprise `@EE_VERSION@`.

   ```bash
   sudo apt-get update
   sudo apt-get install emqx-enterprise=@EE_VERSION@
   ```

5. Start EMQX and check that the node is running.

   ```bash
   sudo systemctl start emqx
   sudo emqx ctl status
   ```

## Manual package installation

EMQX supports installation via deb packages or tar.gz packages. For installation on other supported systems or to try other versions, please visit the [EMQX Enterprise download site](https://www.emqx.com/en/downloads-and-install/enterprise) for installation information.

### Install with deb

1. Go to the official download page and select the [**Ubuntu** tab](https://www.emqx.com/en/downloads-and-install/enterprise?os=Ubuntu).
2. Select the EMQX version you want to install. In the **Package Type** dropdown, select the `deb` package that matches your Ubuntu version and CPU architecture.
3. Click the link below to download. You can also follow the command-line guide steps for downloading and installing.

#### Start EMQX

Start EMQX as a systemd service.

```bash
sudo systemctl start emqx
```

::: tip
Starting from EMQX 6.3.0, set boot-time environment variables such as `EMQX_SECURITY_PROFILE` in `/etc/emqx/emqx.env`. The `emqx` command loads this file whenever it runs, including during a service start, a foreground start, and `emqx ctl`. Package upgrades preserve your changes to this file. Restart the EMQX node to apply changes to boot-time environment variables. See [Boot-Time Environment Variables](../../guides/configuration/configuration.md#boot-time-environment-variables).
:::

#### Uninstall EMQX

To uninstall EMQX, run:

```
sudo apt remove --purge emqx-enterprise
```

### Install with tar.gz

1. Go to the official download page and select the [**Ubuntu** tab](https://www.emqx.com/en/downloads-and-install/enterprise?os=Ubuntu).
2. Select the EMQX version you want to install. In the **Package Type** dropdown, select the `tar.gz` package that matches your Ubuntu version and CPU architecture.
3. Click the link below for downloading. You can also follow the command-line guide steps for downloading and installing.

#### Start EMQX

After the installation, run the command below to start EMQX.

```bash
./emqx/bin/emqx foreground
```
