# Load Secrets from a File

Many EMQX configuration fields hold sensitive values: SSL listener key passphrases, bridge and connector passwords, OIDC client secrets, S3 secret access keys, API keys, and similar. To avoid embedding these values directly in `emqx.conf` or in API requests, EMQX supports a `file://` URL prefix for secret-typed fields. When a component uses the secret, EMQX reads its value from the referenced file.

## Syntax

For any field documented as a secret (or whose dashboard tooltip mentions the `file://` option), use the form:

```text
file://<path-to-file>
```

The path can be absolute or relative to the EMQX working directory. Starting from EMQX 6.3.4, `file://` references in secret-typed fields must meet these requirements:

- The path must resolve to a regular file. EMQX follows symbolic links and checks the target file.
- The file must contain valid UTF-8 text. The only allowed control characters are tabs, carriage returns, and line feeds.
- The file size must be at or below `node.secret_file_max_size`, which defaults to `1MB` (1,048,576 bytes). EMQX checks the raw file size before trimming trailing whitespace. Changes to this setting take effect when the node restarts.

EMQX uses the file contents as the secret value after removing trailing whitespace, such as newlines, carriage returns, spaces, and tabs. Leading and internal content is preserved.

Examples:

```hocon
# SSL listener key passphrase loaded from a file
listeners.ssl.default.ssl_options.password = "file://etc/certs/key-passphrase"

# MQTT bridge password loaded from a file
bridges.mqtt.upstream.password = "file:///run/secrets/upstream-mqtt-password"
```

## Cluster Considerations

When running EMQX in a cluster, every node that reads the configuration must be able to resolve the file path:

- The file must exist on every EMQX node that loads the configuration. The same path resolves to a per-node file; EMQX does not copy the file between nodes.
- The file's content should match across nodes; otherwise different nodes will use different secret values for the same configuration field.
- When you update the configuration through the Dashboard or REST API, EMQX propagates the `file://...` reference to all nodes. Each node reads its local file when a component uses the secret.

A common pattern is to provision the secret file via your deployment tooling (Kubernetes Secrets, Ansible, configuration management) before EMQX starts, with the same path on every node.

## Where It Applies

In global configuration, secret-typed fields support `file://` references. Examples include:

- **SSL/TLS listeners**: `listeners.<type>.<name>.ssl_options.password` (the key passphrase). See [Enable SSL/TLS](../network/emqx-mqtt-tls.md).
- **Bridges and connectors**: passwords, API keys, secret access keys, JWT tokens, and service account JSON credentials such as `service_account_json`.
- **Cluster Linking**: `cluster.links[].password`.
- **Dashboard SSO (OIDC)**: `dashboard.sso.oidc.secret`.
- **License**: `license.key` (the license string itself). See [License Configuration](./license.md).
- **AI completion**: `ai.completion_profile.api_key`.

The Dashboard tooltips for these fields indicate that they support the `file://` format.

### Namespace Configurations <Badge type="tip" text="6.3.4+" />

EMQX rejects `file://` references in secret-typed fields in namespace configurations, including connectors, actions, and sources. If a namespace user submits such a reference in a REST API request to create, update, or test a configuration, EMQX returns `400 BAD_REQUEST` and identifies the field.

EMQX validates the entire configuration section being updated. For example, a file reference in a secret-typed field of one connector can block an update to another connector in the same namespace.

- **Before upgrading to 6.3.4**, replace each file reference in a namespace secret field with the file contents after removing trailing whitespace.
- **After upgrading**, existing connectors, actions, and sources can continue using their file references. EMQX checks for these references when you update the configuration.
  - If the remaining references in a configuration section are all in one resource, edit that resource and replace every reference with the actual secret value in the same update.
  - If the references are spread across multiple resources in the same section, such as `connectors`, `actions`, or `sources`, updating one resource at a time fails because other references remain in the section. Prepare a HOCON file with the affected resources and their secret values set directly. Load it with `emqx ctl conf load --namespace <namespace> --merge <file>`. You can also import a backup that replaces all the remaining references in that section. Once the update succeeds, retry the original change.
- **Before importing a backup**, replace file references in secret fields in the backup and check for references in the target namespace that would remain after the merge.

  EMQX rejects any merged section that still contains a `file://` secret, even if a global administrator runs the import. The import API returns `400 BAD_REQUEST`. Other configuration sections may still take effect.

## Load the Node Cookie from a File

Starting from EMQX 6.3.0, `node.cookie` and its environment-variable override, `EMQX_NODE__COOKIE`, accept `file://`. This is an explicit exception to the default behavior of `string` fields.

To avoid storing the node cookie in plain text in `emqx.conf`, set `node.cookie` to a file URL:

```hocon
node.cookie = "file:///run/secrets/emqx-cookie"
```

Alternatively, set `EMQX_NODE__COOKIE`:

```bash
export EMQX_NODE__COOKIE='file:///run/secrets/emqx-cookie'
```

The path can reference a regular file or a FIFO (named pipe). EMQX resolves the node cookie once during boot. Configuration reloads do not read the file or FIFO again.

When you use a FIFO, the orchestrator must write the cookie to the FIFO on every boot before invoking any other `emqx` command, such as `emqx ctl`. Commands invoked after the node starts obtain the cookie from the running node instead of reading the FIFO again.

The startup script removes trailing newline characters from the file content. The node fails to start if the referenced path does not exist, the file is empty, or the resolved cookie contains a backslash, single quote, double quote, or space.

EMQX passes the resolved cookie directly to the Erlang VM without writing it to the generated `data/configs/vm.*.args` file. In clustered deployments, provision the file or FIFO on every node and ensure that each node reads the same cookie. For more information, see [Set Node Cookie](../cluster/security.md#set-node-cookie).

## Logging and Redaction

EMQX redacts the values of secret-typed fields in logs and HTTP API responses. For a `file://` value, EMQX logs the file path but not its contents. The resolved secret value is never logged.

## Troubleshoot Secret File Loading

If a file fails validation, EMQX rejects its contents. The `secret_file_rejected` error can appear in a connector's status reason. If the error includes a file path and a `reason`, use the path to locate the file and match the `reason` to the list below.

- `not_regular_file`: Use a regular file. If the path uses a symbolic link, check the target.
- `too_large`: Check the file size against `node.secret_file_max_size`. The limit includes trailing whitespace.
- `invalid_utf8`: Save the file as valid UTF-8 text.
- `control_character`: Remove all control characters except tabs, carriage returns, and line feeds.

If you see `failed_to_read_secret_file`, check that the path resolves to an existing file and that EMQX can read it. In a cluster, check the local file on each node that uses the secret.

## When Not to Use `file://`

Except for explicitly documented fields such as `node.cookie`, a plain `string` field treats a `file://` value as a literal string, not as a file reference. Check the schema type and field documentation before assuming that `file://` is supported.
