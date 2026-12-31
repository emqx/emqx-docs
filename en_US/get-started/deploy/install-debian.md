# Install EMQX on Debian

This page guides you on installing and starting the latest EMQX on the Debian system.

Supported versions:

- Debian 13
- Debian 12
- Debian 11

For installation on other systems or to install other versions, visit the [EMQX Enterprise download site](https://www.emqx.com/en/downloads-and-install/enterprise). 

::: tip
Starting from EMQX 6.3.0, DEB installations support the same `/opt/emqx/...` paths as the Docker image. For the path mappings, see [Files and Directories](./install.md#files-and-directories).
:::

## Install with APT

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

## Install with deb

1. Go to the download site and select the [**Debian** tab](https://www.emqx.com/en/downloads-and-install/enterprise?os=Debian).
2. Select the latest version `@EE_VERSION@`. From the **Package Type** dropdown, select the `deb` package according to the Debian version and CPU architecture as needed.
3. Click the link below to download. You can also follow the command instructions on the page.


### Start EMQX

Start EMQX as a systemd service, run:

```bash
sudo systemctl start emqx
```

::: tip
Starting from EMQX 6.3.0, set boot-time environment variables such as `EMQX_SECURITY_PROFILE` in `/etc/emqx/emqx.env`. The `emqx` command loads this file whenever it runs, including during a service start, a foreground start, and `emqx ctl`. Package upgrades preserve your changes to this file. Restart the EMQX node to apply changes to boot-time environment variables. See [Boot-Time Environment Variables](../../guides/configuration/configuration.md#boot-time-environment-variables).
:::

### Uninstall EMQX

To uninstall EMQX, run:

  ```shell
sudo apt remove --purge emqx-enterprise
  ```

## Install with tar.gz

1. Go to the download site and select the [**Debian** tab](https://www.emqx.com/en/downloads-and-install/enterprise?os=Debian).
2. Select the latest version `@EE_VERSION@`. From the **Package Type** dropdown, select the `tar.gz` package according to the Debian version and CPU architecture as needed.
3. Click the link below to download. You can also follow the command instructions on the page.

### Start EMQX

After the installation, run the command below to start EMQX.

```bash
./emqx/bin/emqx foreground
```
