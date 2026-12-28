# Rule SQL User-Defined Functions (UDF)

Use the `emqx_rule_udf` plugin to call your own functions from Rule SQL. For example, you can convert the temperature in an MQTT message before passing it to a rule action. EMQX stores your programs, and an external function server runs them. The plugin is available in beta starting with EMQX Enterprise 6.3.4.

## Quick Start

In this example, you create and test a Python function in the Dashboard, then call it from a rule to convert a temperature from Celsius to Fahrenheit.

Before you begin, make sure EMQX Enterprise 6.3.4 or later and Docker are available on the same host, with EMQX running directly on the host. Sign in to the Dashboard as a global administrator. This role can create, edit, delete, and test programs. Programs are shared across namespaces. Namespaced users can read them and call them from rules.

### Install and Start the Plugin

Download the `emqx_rule_udf` package for your EMQX release from the [Download](#download) section. Follow [Install and Manage Plugins](../../plugin-management.md#install-and-manage-plugins) to install and start it as a cluster-managed plugin. If you use a custom `EMQX_FEATURES` list, include `plugins` and `data_integration`.

### Start the Function Server

Run the reference function server version 0.3.1 or later. Keep the generated token for the next step.

```bash
UDF_TOKEN="$(openssl rand -hex 32)"
docker run -d --name emqx-rule-udf-server -p 127.0.0.1:8080:8080 \
  -e UDF_TOKEN="$UDF_TOKEN" \
  --read-only --cap-drop ALL --security-opt no-new-privileges \
  --pids-limit 256 --memory 1g \
  ghcr.io/emqx/emqx-rule-udf-wasm-server:0.3.1
```

If EMQX runs in a separate container, use an address reachable from that container in place of `127.0.0.1` when configuring the plugin. For a multi-node deployment, see [Deploy the Function Server in a Cluster](#deploy-the-function-server-in-a-cluster).

### Configure the Function Server Connection

In the Dashboard, go to **Management** -> **Plugins** and open the configuration for `emqx_rule_udf`. For the local example, enter `http://127.0.0.1:8080` in **Function Server URL** and the generated `UDF_TOKEN` value in **Token**. Leave **CA Certificate File** empty and save the configuration. For HTTPS settings or an API example, see [Configuration Reference](#configuration-reference).

### Create and Test a Function

1. In the Dashboard, open the program editor for `emqx_rule_udf` from **Management** -> **Plugins**. Click **New program** and enter `temp-convert.py` as the name.
2. Select the `python3` runtime and enter this source.

   ```python
   def handle(payload):
       return {"temp_f": round(payload["temp_c"] * 9 / 5 + 32, 1)}
   ```

3. Click **Save**. Enter `[{"temp_c":30}]` in **Arguments, as a JSON array**, then click **Run saved version**. The result contains `{"temp_f":86.0}`.

When you save a program, the function server validates its source. The maximum source size is 64 KiB. Program names can contain 1 to 64 characters from `A-Z`, `a-z`, `0-9`, `.`, `_`, and `-`. The first character must be a letter, a digit, `_`, or `-`.

### Call the Function from a Rule

The first argument to `udf(...)` is the saved program name. EMQX passes the remaining arguments to the program in order. For messages whose topics match `sensors/#`, the rule decodes the JSON payload and passes it to the function.

```sql
SELECT udf('temp-convert.py', json_decode(payload)) AS out FROM "sensors/#"
```

Use the [rule test](../../../../develop/data-integration/rule-get-started.md#test-the-sql-before-adding-an-action) with topic `sensors/1` and payload `{"temp_c":30}`. The expected result is `{"out":{"temp_f":86.0}}`. Rule actions can reference the converted temperature as `${out.temp_f}`.

## Configuration Reference

### Save the Configuration Through the API

To save the configuration through the API, use `PUT /api/v5/plugins/emqx_rule_udf-<version>/config`. Replace `<version>` with the installed plugin version and `<UDF_TOKEN>` with the function server token. Send a configuration such as the following.

```json
{
  "server": {
    "url": "http://127.0.0.1:8080",
    "token": "<UDF_TOKEN>",
    "cacertfile": "",
    "pool_size": 8,
    "connect_timeout_ms": 5000,
    "request_timeout_ms": 2000
  }
}
```

- Include both `server.token` and `server.cacertfile` in every API update. Omitting either field returns HTTP `400` with `BAD_CONFIG`. Set `token` to `""` if the function server has no authentication. Set `cacertfile` to `""` if you use HTTP or rely on the default CA trust settings for HTTPS.
- For an `https://` URL, the plugin verifies the server certificate and hostname. To specify CA certificates, set `cacertfile` to the path of a PEM file available on every EMQX node. With an empty value, the plugin uses the CAs in `node.trusted_certs` or, if that setting is unset, the operating system's CAs.
- `pool_size` sets the number of HTTP connections per node. Set `request_timeout_ms` longer than the function server's call timeout.

### Verify the Connection Through the API

To verify connectivity, send `GET /api/v5/plugin_api/emqx_rule_udf/server`. A response with `"reachable": true` confirms the plugin can reach the server. The response includes the runtimes the server supports.

### Check Plugin Configuration After a Cluster Restart

If the whole cluster stops and the first node to restart missed the last configuration update, save the intended configuration again after all nodes are back online. The first node keeps its older configuration, which subsequent nodes can copy.

EMQX sends configuration updates to running nodes that report the plugin version being updated. On startup, a node tries to get the configuration for that plugin version from its running peers. If none can provide it, the node uses its local configuration or, if no local configuration exists, the initial configuration from the plugin package.

## Deploy the Function Server in a Cluster

You can run a function server alongside each EMQX node or run multiple servers behind a load balancer. Use a URL that every EMQX node can reach. Function servers behind a load balancer can run without shared storage.

EMQX communicates with the function server over HTTP or HTTPS using the [emqx-rule-udf/1 protocol](https://github.com/emqx/emqx/blob/d2dd12799b16a315cb24b4941923bf35eb947048/plugins/emqx_rule_udf/PROTOCOL.md). The reference server runs Python 3 in a WebAssembly sandbox with time and memory limits. Programs in this sandbox cannot access files, the network, processes, or environment variables.

### Run Functions After a Function Server Restart

After a function server restarts, you can call functions without manually reloading the programs. A server may return `FUNCTION_NOT_FOUND` after a restart, after evicting a program from its cache, or when a call reaches another instance that hasn't loaded the program. When EMQX receives this error, it includes the saved program in the request and retries the call once.

## Back Up and Restore

The Dashboard and `emqx ctl data export` cluster backups exclude this plugin's configuration and programs. Back them up separately.

### Back Up Configuration and Programs

1. Read the configuration with `GET /api/v5/plugins/emqx_rule_udf-<version>/config`. If a token is set, the API returns it as `******`. Save the actual token separately in a secure location. Back up the PEM file if `server.cacertfile` points to one.
2. List programs with `GET /api/v5/plugin_api/emqx_rule_udf/programs`. Use `GET /api/v5/plugin_api/emqx_rule_udf/programs/{name}` to back up each program's source code and runtime name. EMQX replicates the programs across nodes. The local copies under `<data_dir>/plugins/emqx_rule_udf/programs/` contain only the source code.

### Restore Configuration and Programs

1. Replace any masked `server.token` value with the actual token. If you configured a PEM file, restore it to the configured path on every EMQX node.
2. Restore the configuration with `PUT /api/v5/plugins/emqx_rule_udf-<version>/config`, using the installed plugin version in the path.
3. Restore each program with `PUT /api/v5/plugin_api/emqx_rule_udf/programs/{name}`, sending its `source` and `runtime`. EMQX uses the restored configuration to reach the function server and validate each program.

<!-- PLUGIN-DOWNLOADS:BEGIN (auto-generated, do not edit) -->

## Download

Tarballs for each EMQX release:

| EMQX Version | Plugin Version | Package |
|---|---|---|
| 6.3.4 | 0.1.0 | [emqx_rule_udf-0.1.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_rule_udf-0.1.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_rule_udf-0.1.0.sha256)) |

<!-- PLUGIN-DOWNLOADS:END -->
