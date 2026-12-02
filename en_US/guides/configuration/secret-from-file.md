# Load Secrets from a File

Many EMQX configuration fields hold sensitive values, including SSL listener key passphrases, connector passwords, OIDC client secrets, S3 secret access keys, and API keys. In global configuration, you can use a `file://` reference in secret-typed fields to keep these values out of `emqx.conf` and API requests. EMQX reads the value from the referenced file at startup and on each configuration reload. Starting with EMQX 6.0.5, set secret values directly in namespace configurations.

## Syntax

Use the following format for a secret-typed field that accepts file references:

```text
file://<path-to-file>
```

The path can be absolute or relative to the EMQX working directory. The file's entire content is used as the secret value, with one transformation:

- Trailing whitespace is stripped. Any trailing newline, carriage return, space, or tab characters are removed. The leading and inner content is taken verbatim.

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
- When you set a supported file reference through the Dashboard or REST API, EMQX propagates the file reference to all nodes as part of the configuration update. Each node reads the secret from its local copy of the file.

A common pattern is to provision the secret file via your deployment tooling (Kubernetes Secrets, Ansible, configuration management) before EMQX starts, with the same path on every node.

## Where It Applies

The `file://` convention applies to secret-typed fields in global configuration. Examples include:

- **SSL/TLS listeners**: `listeners.<type>.<name>.ssl_options.password` (the key passphrase). See [Enable SSL/TLS](../network/emqx-mqtt-tls.md).
- **Bridges and connectors**: passwords, API keys, secret access keys, JWT tokens, and service account JSON credentials such as `service_account_json`.
- **Cluster Linking**: `cluster.links[].password`.
- **Dashboard SSO (OIDC)**: `dashboard.sso.oidc.secret`.
- **License**: `license.key` (the license string itself). See [License Configuration](./license.md).
- **AI completion**: `ai.completion_profile.api_key`.

The Dashboard tooltip can indicate that a field supports `file://`. Check the namespace restriction below before using a file reference.

### Namespace Configurations <Badge type="tip" text="6.0.5+" />

EMQX rejects `file://` references in secret-typed fields in namespace configurations, including connectors, actions, and sources. If a namespace user submits such a reference in a REST API request to create, update, or test a configuration, EMQX returns `400 BAD_REQUEST` and identifies the field.

EMQX validates the entire configuration section being updated. For example, a file reference in a secret-typed field of one connector can block an update to another connector in the same namespace.

- **Before upgrading to 6.0.5**, replace each file reference in a namespace secret field with the file contents after removing trailing whitespace.
- **After upgrading**, existing connectors, actions, and sources can continue using their file references. EMQX checks for these references when you update the configuration.
  - If the remaining references in a configuration section are all in one resource, edit that resource and replace every reference with the actual secret value in the same update.
  - If the references are spread across multiple resources in the same section, such as `connectors`, `actions`, or `sources`, updating one resource at a time fails because other references remain in the section. Prepare a HOCON file with the affected resources and their secret values set directly. Load it with `emqx ctl conf load --namespace <namespace> --merge <file>`. You can also import a backup that replaces all the remaining references in that section. Once the update succeeds, retry the original change.
- **Before importing a backup**, replace file references in secret fields in the backup and check for references in the target namespace that would remain after the merge.

  EMQX rejects any merged section that still contains a `file://` secret, even if a global administrator runs the import. The import API returns `400 BAD_REQUEST`. Other configuration sections may still take effect.

## Logging and Redaction

EMQX redacts secret values from logs and HTTP API responses. When a secret is configured as a `file://...` URL, EMQX logs the path itself (not the file's content), so operators can still verify which file the node is reading. The secret value extracted from the file is never logged.

## When Not to Use `file://`

If a configuration field is plain `string` (not a secret-typed field), prefixing the value with `file://` will be treated as a literal string, not as a file reference. Check the schema type for each field before assuming `file://` is supported.
