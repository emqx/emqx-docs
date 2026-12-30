# 规则 SQL 自定义函数（UDF）

使用 `emqx_rule_udf` 插件，可以在规则 SQL 中调用自定义函数，例如在将 MQTT 消息交给规则动作之前转换其中的温度值。EMQX 保存程序，由外部函数服务器运行。该插件从 EMQX 企业版 6.3.4 开始以 Beta 版提供。

## 快速开始

本示例演示如何在 Dashboard 中创建并测试一个 Python 函数，再从规则中调用该函数，将摄氏温度转换为华氏温度。

开始前，请确保同一台主机上有 EMQX 企业版 6.3.4 或更高版本和 Docker，且 EMQX 直接运行在主机上。请以全局管理员身份登录 Dashboard。全局管理员可以创建、编辑、删除和测试程序。程序在各命名空间之间共享，命名空间中的用户可以读取程序并在规则中调用。

### 安装并启动插件

从[下载](#下载)部分获取与 EMQX 版本对应的 `emqx_rule_udf` 插件包。参照[安装和管理插件](../../plugin-management.md#安装和管理插件)，以集群管理方式安装并启动插件。如果使用自定义的 `EMQX_FEATURES` 列表，请在其中加入 `plugins` 和 `data_integration`。

### 启动函数服务器

启动 0.3.1 或更高版本的参考函数服务器。请保留生成的令牌，供下一步使用。

```bash
UDF_TOKEN="$(openssl rand -hex 32)"
docker run -d --name emqx-rule-udf-server -p 127.0.0.1:8080:8080 \
  -e UDF_TOKEN="$UDF_TOKEN" \
  --read-only --cap-drop ALL --security-opt no-new-privileges \
  --pids-limit 256 --memory 1g \
  ghcr.io/emqx/emqx-rule-udf-wasm-server:0.3.1
```

如果 EMQX 运行在独立容器中，配置插件时请将 `127.0.0.1` 改为该容器可访问的地址。多节点部署参见[在集群中部署函数服务器](#在集群中部署函数服务器)。

### 配置函数服务器连接

在 Dashboard 中进入**管理** -> **插件**，打开 `emqx_rule_udf` 的配置。本地示例中，在**函数服务器 URL** 中填写 `http://127.0.0.1:8080`，在**令牌**中填写生成的 `UDF_TOKEN` 值，**CA 证书文件**留空，然后保存配置。HTTPS 设置和 API 示例参见[配置参考](#配置参考)。

### 创建并测试函数

1. 在 Dashboard 中进入**管理** -> **插件**，打开 `emqx_rule_udf` 的程序编辑器。点击 **New program**，将程序命名为 `temp-convert.py`。
2. 选择 `python3` 运行时，并输入以下源代码。

   ```python
   def handle(payload):
       return {"temp_f": round(payload["temp_c"] * 9 / 5 + 32, 1)}
   ```

3. 点击 **Save**。在 **Arguments, as a JSON array** 中输入 `[{"temp_c":30}]`，然后点击 **Run saved version**。结果包含 `{"temp_f":86.0}`。

保存程序时，函数服务器会校验源代码。源代码大小上限为 64 KiB。程序名称长度为 1 到 64 个字符，可包含 `A-Z`、`a-z`、`0-9`、`.`、`_` 和 `-`，首字符须为字母、数字、`_` 或 `-`。

### 在规则中调用函数

`udf(...)` 的第一个参数是已保存的程序名称。EMQX 会将其余参数按顺序传给程序。对于主题匹配 `sensors/#` 的消息，以下规则会解码 JSON Payload，然后将解码后的数据传给函数。

```sql
SELECT udf('temp-convert.py', json_decode(payload)) AS out FROM "sensors/#"
```

在[测试规则](../../../../develop/data-integration/rule-get-started.md#添加动作前测试-sql)时，将主题设为 `sensors/1`，将 Payload 设为 `{"temp_c":30}`。预期结果为 `{"out":{"temp_f":86.0}}`。规则动作可以通过 `${out.temp_f}` 引用转换后的温度。

## 配置参考

### 通过 API 保存配置

通过 `PUT /api/v5/plugins/emqx_rule_udf-<version>/config` 保存配置。将 `<version>` 替换为已安装的插件版本，将 `<UDF_TOKEN>` 替换为函数服务器的令牌。请求体可参考以下配置。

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

- 每次通过 API 更新配置时，都必须提供 `server.token` 和 `server.cacertfile`。缺少任一字段都会返回 HTTP `400` 和 `BAD_CONFIG` 错误码。函数服务器未启用认证时，将 `token` 设为 `""`。使用 HTTP，或使用 HTTPS 且采用默认 CA 信任设置时，将 `cacertfile` 设为 `""`。
- 使用 `https://` URL 时，插件会验证服务器证书和主机名。如需指定 CA 证书，请将 `cacertfile` 设为 PEM 文件的路径，并确保每个 EMQX 节点上都有该文件。该字段为空时，插件信任 `node.trusted_certs` 中的 CA。如果未设置 `node.trusted_certs`，则信任操作系统的 CA。
- `pool_size` 指定每个节点的 HTTP 连接数。请将 `request_timeout_ms` 设为大于函数服务器的调用超时时间。

### 通过 API 验证连接

通过 `GET /api/v5/plugin_api/emqx_rule_udf/server` 验证连通性。如果响应包含 `"reachable": true`，则表示插件可以访问函数服务器。响应中也会列出服务器支持的运行时。

### 在集群重启后检查插件配置

如果集群全部停止，且第一个启动的节点错过了上一次配置更新，请在所有节点恢复后重新保存所需的配置。第一个启动的节点会保留旧配置，后续启动的节点可能复制这份旧配置。

EMQX 会将配置更新分发给正在运行且报告该插件版本的节点。节点启动时，会尝试从正在运行的其他节点获取同一插件版本的配置。如果没有节点能提供配置，该节点会使用本地配置。如果本地没有配置，则使用插件包中的初始配置。

## 在集群中部署函数服务器

可以为每个 EMQX 节点单独运行一个函数服务器，也可以在负载均衡器后部署多台函数服务器。请使用每个 EMQX 节点都能访问的 URL。负载均衡器后的函数服务器无需共享存储。

EMQX 通过 HTTP 或 HTTPS 与函数服务器通信，双方使用 [emqx-rule-udf/1 协议](https://github.com/emqx/emqx/blob/d2dd12799b16a315cb24b4941923bf35eb947048/plugins/emqx_rule_udf/PROTOCOL.md)。参考服务器在 WebAssembly 沙箱中运行 Python 3，并限制程序的执行时间和内存用量。沙箱中的程序无法访问文件、网络、进程或环境变量。

### 在函数服务器重启后运行函数

函数服务器重启后，无需手动重新加载程序即可继续调用函数。服务器重启、程序被移出缓存，或调用被转发到尚未加载该程序的实例时，服务器可能返回 `FUNCTION_NOT_FOUND`。EMQX 收到该错误后，会在请求中附上已保存的程序并重试一次。

## 备份和恢复

通过 Dashboard 或 `emqx ctl data export` 创建的集群备份不包含此插件的配置和程序，需要单独备份。

### 备份配置和程序

1. 通过 `GET /api/v5/plugins/emqx_rule_udf-<version>/config` 读取配置。如果配置了令牌，该 API 会将其显示为 `******`。请另行妥善保存真实令牌。如果 `server.cacertfile` 指向 PEM 文件，也请备份该文件。
2. 通过 `GET /api/v5/plugin_api/emqx_rule_udf/programs` 获取程序列表，再通过 `GET /api/v5/plugin_api/emqx_rule_udf/programs/{name}` 备份每个程序的源代码和运行时名称。EMQX 会在节点之间复制程序。`<data_dir>/plugins/emqx_rule_udf/programs/` 下的本地副本只包含源代码。

### 恢复配置和程序

1. 如果 `server.token` 的值已被遮盖，请用真实令牌替换。如果配置引用了 PEM 文件，请将该文件恢复到每个 EMQX 节点上的配置路径。
2. 通过 `PUT /api/v5/plugins/emqx_rule_udf-<version>/config` 恢复配置，路径中的版本号使用已安装的插件版本。
3. 通过 `PUT /api/v5/plugin_api/emqx_rule_udf/programs/{name}` 恢复每个程序，并提供 `source` 和 `runtime`。EMQX 使用恢复后的配置访问函数服务器并校验程序。

<!-- PLUGIN-DOWNLOADS:BEGIN (auto-generated, do not edit) -->

## 下载

各 EMQX 版本对应的插件安装包：

| EMQX 版本 | 插件版本 | 安装包 |
|---|---|---|
| 6.3.4 | 0.1.0 | [emqx_rule_udf-0.1.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_rule_udf-0.1.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_rule_udf-0.1.0.sha256)) |

<!-- PLUGIN-DOWNLOADS:END -->
