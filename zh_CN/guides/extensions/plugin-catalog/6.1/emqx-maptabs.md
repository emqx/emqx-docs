# 映射表（Mapping Tables）

EMQX Mapping Tables 插件为 Rule SQL 提供命名 mapping table。当规则需要将稳定的标识符、编码或二进制字段 ID 映射为结构化值时，可以使用该插件，避免在 SQL 语句中维护较长的 `CASE WHEN` 表达式。

该插件从 EMQX 6.1.5 开始可用。EMQX 6.1.6 对应的插件版本 0.2.0 提供映射表 REST API。请先安装并启动该插件，再在 Rule SQL 中使用 `maptab_lookup`。

可通过 [`emqx ctl maptabs` CLI](#cli-命令) 或 [REST API](#rest-api) 加载映射表数据。EMQX 将数据存储在复制数据库中。规则可使用 `maptab_lookup` SQL 函数查询这些表。函数签名和 SQL 示例参见[内置 SQL 函数](../../../../develop/data-integration/rule-sql-builtin-functions.md)。

## 映射表格式

通过 CLI 加载 JSON 文件时，文件名去掉 `.json` 扩展名后作为表名。通过 REST API 上传表数据时，表名由请求路径指定。表名只能包含 ASCII 字母、数字、下划线和连字符。

JSON 文件必须包含一个由行对象组成的数组。每一行必须包含 `key` 字段。该行中除 `key` 以外的所有字段组成该行的值映射。

示例：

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

`key` 必须是 JSON integer 或 string。原生 JSON 类型会被保留，因此整数 `50` 和字符串 `"50"` 是不同的 Key。

加载采用 fail-closed 行为。文件存在以下任一问题时，EMQX 会拒绝整个文件并保留此前的表版本：

- JSON 格式无效
- 顶层值不是数组
- 行不是对象
- 行缺少 `key`
- 存在重复 Key
- Key 类型为 float、boolean、null、array 或 object

## CLI 命令

使用 `emqx ctl maptabs` CLI 管理 mapping table。

| 命令 | 说明 |
| --- | --- |
| `emqx ctl maptabs list` | 列出本节点缓存的表，包括行数和版本。 |
| `emqx ctl maptabs status` | 列出所有运行中节点上的表，可用于检测缓存漂移。 |
| `emqx ctl maptabs load <file>` | 校验表 JSON 文件，并将其复制到所有节点。 |
| `emqx ctl maptabs reload` | 在所有运行中节点上从存储重建缓存，可用于在需要时重新同步缓存。 |
| `emqx ctl maptabs get <name>` | 输出指定表中存储的 JSON 内容。 |
| `emqx ctl maptabs delete <name>` | 从所有节点删除指定表。 |

除 `emqx ctl maptabs get <name>` 在表存在时会直接输出存储的表 JSON 内容外，其他命令均输出 JSON。

## REST API

基础路径为 `/api/v5/plugin_api/emqx_maptabs`。插件 API 网关接受 `plugin_api` 或 `system` 权限范围。使用 API 密钥认证时，请根据操作选择角色。

- 调用 `PUT`、`DELETE` 和 `POST /reload` 需要全局 API 密钥，且角色须为**管理员**。
- 调用 `GET` 端点时，也可以使用角色为**查看者**且具有上述任一权限范围的 API 密钥。

上传示例使用具有受限 `plugin_api` 权限范围的全局**管理员** API 密钥。具体步骤参见[创建 API 密钥](../../../api.md#创建-api-密钥)。

| 方法和相对路径 | 操作 | 成功响应 |
| --- | --- | --- |
| `GET /tables` | 列出每个运行中节点缓存的表。 | `200`，返回数组。每项包含 `node`，以及 `tables`（表元数据）或 `error`（无法列出该节点上的表的原因）。 |
| `GET /tables/<name>` | 读取已存储的表 JSON 内容。 | `200`，返回已存储的 JSON。 |
| `PUT /tables/<name>` | 上传新表或完整替换已有表。 | `200`，返回 `name`、`version`、`row_count` 和 `nodes`。 |
| `DELETE /tables/<name>` | 删除表。 | `204`，无响应体。如果存储中已不存在该表，且所有运行中的节点确认各自的缓存中也不存在该表，同样返回 `204`。 |
| `POST /reload` | 将每个运行中节点的缓存与该节点可见的复制存储内容同步。 | 所有运行中的节点完成同步后，返回 `200` 和 `nodes`。 |

### 上传或替换映射表

将[映射表格式](#映射表格式)一节中的 JSON 数组保存为 `can_signals.json`。运行以下命令，将文件内容作为请求体发送，并将 `Content-Type` 设为 `application/json`。这一次 `PUT` 请求会完成表的校验、存储和加载。

```bash
curl -u '<api_key>:<api_secret>' \
  -X PUT \
  -H 'Content-Type: application/json' \
  --data-binary @can_signals.json \
  'http://127.0.0.1:18083/api/v5/plugin_api/emqx_maptabs/tables/can_signals'
```

EMQX 将通过 API 上传的内容存储为紧凑的 JSON。仅改变输入格式时，`version` 保持不变。读取表时返回已存储的 JSON，其格式和对象字段顺序可能与输入不同。对于 API 上传，`max_table_file_bytes` 限制的是 EMQX 存储的紧凑 JSON 的字节数。

上传时使用不受支持的内容类型会返回 `415 UNSUPPORTED_MEDIA_TYPE`。表名或表数据无效时，包括上传内容超出配置限制时，返回 `400 BAD_REQUEST`。根据校验错误，响应可能包含 `reason`、`row_number`、`key` 或相关限制信息。读取不存在的表会返回 `404 NOT_FOUND`。

### 缓存同步与重试

处理 `PUT` 和 `DELETE` 时，EMQX 先更新复制存储，再等待所有运行中的节点确认结果。

- 对于 `PUT`，各节点确认缓存中已有上传的版本。
- 对于 `DELETE`，各节点确认缓存中已不存在该表。

对于 `POST /reload`，每个运行中的节点会对比缓存与本节点可见的存储内容，只重建缓存中缺失或版本不同的表。节点还会从缓存中移除存储中已不存在的表。

如果 API 未能在截止时间前获得所有运行中节点的确认，则返回 `503 PARTIALLY_APPLIED`。响应中的 `nodes` 列出已确认的节点，`failed_nodes` 列出未确认的节点及原因。对于 `PUT` 或 `DELETE`，已写入存储的变更会保留。对于 `POST /reload`，响应反映哪些节点已完成缓存同步。

查看 `failed_nodes` 中的原因，处理后重试原请求。

- 重试 `PUT` 时，使用相同的表名和 JSON 内容。表版本保持不变，已缓存该版本的节点可直接确认，无需重建缓存。
- 重试 `DELETE` 时，使用相同的表名，让所有运行中的节点确认各自的缓存中已不存在该表。

API 还可能返回以下 HTTP `503` 响应。这些响应码无法用于确认存储变更是否已完成。

- `SERVICE_UNAVAILABLE` 表示插件无法处理该操作，例如插件健康检查失败或存储操作失败。
- `PLUGIN_API_TIMEOUT` 表示插件 API 网关超时，响应中不包含节点确认详情。

## 配置

可通过标准插件配置 API `PUT /api/v5/plugins/<name-vsn>/config` 或插件配置文件管理该插件配置。

以下三个配置项均只接受正整数。如果值为 `0`、负数或非整数，EMQX 会拒绝配置更新。

| 配置项 | 默认值 | 说明 |
| --- | --- | --- |
| `max_tables` | `100` | mapping table 最大数量。超过限制时，加载新表会被拒绝；替换已有表始终允许。 |
| `max_rows_per_table` | `10000` | 单个表的最大行数。行数超过限制的文件会被拒绝。 |
| `max_table_file_bytes` | `10000000` | 表 JSON 文件的最大字节数。CLI 会在读取文件到内存前拒绝超出限制的文件。对于 REST API 上传，该限制按 EMQX 存储的紧凑 JSON 计算。 |

这些限制在加载表时检查。修改限制不会删除或截断已经加载的表。

## 集群行为

该插件将表内容存储在 EMQX 的内置复制数据库中。加载或删除表会复制到集群中的每个节点，各节点会根据存储的表内容重建内存缓存。

请在集群所有节点上安装并启动该插件。如果某个节点在加载或删除表时处于离线状态，该节点重启后会自动同步这些更新并重建缓存。

缓存更新对读取方是原子的。规则查询会看到旧版本或新版本的表，不会看到部分更新。

## 访问和共享

管理员可通过 CLI 管理映射表，也可在支持 REST API 的版本中通过 API 管理。这些表在租户命名空间之间共享。无论客户端是否属于多租户命名空间，查询都会返回相同的行。

如果不同租户需要使用不同的行，请将租户信息编码到表数据中。例如，在查询 Key 中包含租户：

```sql
maptab_lookup('signals', concat([client_attrs.tns, ':', item_id]))
```

`concat` 的列表形式会按顺序拼接所有元素，并将非字符串元素转换为对应的字符串表示。

也可以为每个租户使用一张表，并在规则中组合表名。请对表中的每个 Key 和每个查询位置使用一致的约定。

<!-- PLUGIN-DOWNLOADS:BEGIN (auto-generated, do not edit) -->

## 下载

各 EMQX 版本对应的插件安装包：

| EMQX 版本 | 插件版本 | 安装包 |
|---|---|---|
| 6.1.5 | 0.1.2 | [emqx_maptabs-0.1.2.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.1.5/emqx_maptabs-0.1.2.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.1.5/emqx_maptabs-0.1.2.sha256)) |
| 6.1.6 | 0.2.0 | [emqx_maptabs-0.2.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.1.6/emqx_maptabs-0.2.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.1.6/emqx_maptabs-0.2.0.sha256)) |

<!-- PLUGIN-DOWNLOADS:END -->
