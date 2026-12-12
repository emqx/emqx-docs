# Mapping Tables

The EMQX Mapping Tables plugin provides named mapping tables for Rule SQL. Use this plugin when a rule needs to map stable identifiers, codes, or binary field IDs to structured values without maintaining long `CASE WHEN` expressions in the SQL statement.

This plugin is available starting from EMQX 6.1.5. Starting from EMQX 6.1.6, the mapping table REST API is available in version 0.2.0 of the Mapping Tables plugin. Install and start the plugin before using `maptab_lookup` in Rule SQL.

Load mapping table data through the [`emqx ctl maptabs` CLI](#cli-commands) or the [REST API](#rest-api). EMQX stores the data in its replicated database. Rules query the tables with the `maptab_lookup` SQL function. For function signatures and SQL examples, see [Built-in SQL Functions](../../../../develop/data-integration/rule-sql-builtin-functions.md).

## Mapping Table Format

When you load a JSON file through the CLI, the file name without the `.json` extension becomes the table name. When you upload table data through the REST API, the request path specifies the table name. Table names can contain only ASCII letters, digits, underscores, and hyphens.

The JSON file must contain an array of row objects. Each row must include a `key` field. All other fields in the row form the row's value map.

Example:

```json
[
  {
    "key": 1,
    "signal_name": "temperature_c",
    "start_bit": 17,
    "length": 8,
    "type": "integer",
    "signedness": "signed",
    "endian": "big"
  },
  {
    "key": 2,
    "signal_name": "pressure_kpa",
    "start_bit": 17,
    "length": 32,
    "type": "float",
    "signedness": "unsigned",
    "endian": "big"
  }
]
```

A `key` must be a JSON integer or string. Native JSON types are preserved, so the integer `50` and the string `"50"` are different keys.

Loading is fail-closed. EMQX rejects the whole file and keeps the previous table version when the file contains any of the following issues:

- invalid JSON
- a top-level value that is not an array
- a row that is not an object
- a row without `key`
- duplicate keys
- a key whose type is float, boolean, null, array, or object

## CLI Commands

Use the `emqx ctl maptabs` CLI to manage mapping tables.

| Command | Description |
| --- | --- |
| `emqx ctl maptabs list` | List tables cached on the local node, including row count and version. |
| `emqx ctl maptabs status` | List tables on every running node. Use this command to detect cache drift. |
| `emqx ctl maptabs load <file>` | Validate a table JSON file and replicate it to all nodes. |
| `emqx ctl maptabs reload` | Rebuild caches from storage on all running nodes. Use this command when caches need to be synchronized again. |
| `emqx ctl maptabs get <name>` | Print the stored JSON content of a table. |
| `emqx ctl maptabs delete <name>` | Delete a table from all nodes. |

All command output is JSON, except that `emqx ctl maptabs get <name>` prints the stored table JSON content directly when the table exists.

## REST API

The base path is `/api/v5/plugin_api/emqx_maptabs`. The plugin API gateway accepts the `plugin_api` or `system` scope. When authenticating with an API key, use the role that matches the operation.

- For `PUT`, `DELETE`, and `POST /reload`, use a global API key with the **Administrator** role.
- For `GET` requests, you can also use an API key with the **Viewer** role and either scope.

For the upload example, use a global **Administrator** API key with the restricted `plugin_api` scope. For instructions, see [Create API Keys](../../../api.md#create-api-keys).

| Method and Relative Path | Operation | Success Response |
| --- | --- | --- |
| `GET /tables` | List the tables cached on each running node. | `200` with an array of entries. Each entry contains `node` and either `tables` (table metadata) or `error` (the reason the node's tables could not be listed). |
| `GET /tables/<name>` | Read the stored JSON content of a table. | `200` with the stored JSON. |
| `PUT /tables/<name>` | Upload a new table or replace an existing table in full. | `200` with `name`, `version`, `row_count`, and `nodes`. |
| `DELETE /tables/<name>` | Delete a table. | `204` with no response body. This also applies if the table is already absent from storage and all running nodes confirm it is absent from their caches. |
| `POST /reload` | Synchronize each running node's cache with its local view of the replicated storage. | `200` with `nodes` once all running nodes have completed synchronization. |

### Upload or Replace a Table

Save the JSON array from [Mapping Table Format](#mapping-table-format) as `can_signals.json`. Run the following command to send the file contents as the request body with `Content-Type: application/json`. The `PUT` request validates, stores, and loads the table in one operation.

```bash
curl -u '<api_key>:<api_secret>' \
  -X PUT \
  -H 'Content-Type: application/json' \
  --data-binary @can_signals.json \
  'http://127.0.0.1:18083/api/v5/plugin_api/emqx_maptabs/tables/can_signals'
```

EMQX stores API uploads as compact JSON. The `version` stays the same if only the input formatting changes. Reading the table returns the stored JSON, whose formatting and object field order may differ from the input. For API uploads, `max_table_file_bytes` applies to the compact JSON stored by EMQX.

An unsupported upload content type returns `415 UNSUPPORTED_MEDIA_TYPE`. Invalid table names or data, including uploads that exceed the configured limits, return `400 BAD_REQUEST`. Depending on the validation error, the response can include `reason`, `row_number`, `key`, or limit details. Reading a table that does not exist returns `404 NOT_FOUND`.

### Cache Synchronization and Retries

For `PUT` and `DELETE`, EMQX first updates the replicated storage. It then waits for every running node to confirm the result.

- For `PUT`, each node confirms that its cache contains the uploaded version.
- For `DELETE`, each node confirms that the table is absent from its cache.

For `POST /reload`, each running node compares its cache with its local view of storage. It rebuilds tables only if they are missing from the cache or their versions differ. It also removes cached tables that are no longer in storage.

If the API cannot obtain confirmation from every running node before its deadline, it returns `503 PARTIALLY_APPLIED`. The response lists confirmed nodes in `nodes` and unconfirmed nodes with their reasons in `failed_nodes`. With `PUT` or `DELETE`, the storage change remains in effect. With `POST /reload`, the response describes which nodes completed cache synchronization.

Check the reasons in `failed_nodes`, address them, and retry the same request.

- For `PUT`, reuse the same table name and JSON content. The version stays the same, so nodes that already have it can confirm it without rebuilding the cache.
- For `DELETE`, reuse the same table name so every running node can confirm that the table is absent from its cache.

The API can also return the following HTTP `503` responses. These codes do not confirm that a storage change completed.

- `SERVICE_UNAVAILABLE` indicates that the plugin could not process the operation, for example because a plugin health check or storage operation failed.
- `PLUGIN_API_TIMEOUT` indicates that the plugin API gateway timed out. The response contains no node confirmation details.

## Configuration

Configure the plugin through the standard plugin configuration API `PUT /api/v5/plugins/<name-vsn>/config` or the plugin configuration file.

All three configuration values must be positive integers. EMQX rejects a configuration update if a value is zero, negative, or not an integer.

| Configuration | Default | Description |
| --- | --- | --- |
| `max_tables` | `100` | Maximum number of mapping tables. Loading a new table beyond this limit is rejected. Replacing an existing table is allowed. |
| `max_rows_per_table` | `10000` | Maximum number of rows in one table. A file with more rows is rejected. |
| `max_table_file_bytes` | `10000000` | Maximum size, in bytes, of a table JSON file. The CLI rejects larger files before reading them into memory. For REST API uploads, the limit applies to the compact JSON stored by EMQX. |

Limits are checked when a table is loaded. Changing a limit does not delete or truncate already loaded tables.

## Cluster Behavior

The plugin stores table content in EMQX's built-in replicated database. Loading or deleting a table is replicated to every node in the cluster, and each node rebuilds its in-memory cache from the stored table content.

Install and start the plugin on all nodes in the cluster. A node that was down during a table load or delete catches up when it restarts and rebuilds its cache from storage.

Cache updates are atomic for readers. A rule lookup sees either the old table version or the new table version, not a partial update.

## Access and Sharing

Administrators can manage mapping tables through the CLI or the REST API when available. The tables are shared across tenant namespaces. A lookup returns the same rows for every client, whether or not the client belongs to a multi-tenancy namespace.

If rows must differ by tenant, encode the tenant in the table data. For example, include the tenant in the lookup key:

```sql
maptab_lookup('signals', concat([client_attrs.tns, ':', item_id]))
```

The list form of `concat` joins all elements in order and converts non-string elements to their string representations.

You can also use one table per tenant and compose the table name in the rule. Apply the same convention to every key in the table and every lookup site.

<!-- PLUGIN-DOWNLOADS:BEGIN (auto-generated, do not edit) -->

## Download

Tarballs for each EMQX release:

| EMQX Version | Plugin Version | Package |
|---|---|---|
| 6.1.5 | 0.1.2 | [emqx_maptabs-0.1.2.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.1.5/emqx_maptabs-0.1.2.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.1.5/emqx_maptabs-0.1.2.sha256)) |
| 6.1.6 | 0.2.0 | [emqx_maptabs-0.2.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.1.6/emqx_maptabs-0.2.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.1.6/emqx_maptabs-0.2.0.sha256)) |

<!-- PLUGIN-DOWNLOADS:END -->
