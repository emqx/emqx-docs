---
description: "通过 HTTP 服务对 MQTT 消息正文编解码，并验证往返转换。"
---

# 使用自定义 HTTP 编解码器

通过自定义 HTTP 服务对消息正文编码或解码。本例对消息执行两次异或，再将第一次编码的结果与恢复后的原文一并重新发布，便于验证往返转换。

异或操作仅用于展示编解码约定。该示例不可用于加密。HTTP 编解码器执行正文转换，HTTP Sink 负责投递，外部 Confluent Schema Registry 则提供 Schema。

## 前提条件

准备 EMQX 企业版测试部署、Dashboard 访问权限、MQTTX CLI 和 Python 3.12。本例使用 Flask 3.1.0。确保 EMQX 可访问编解码服务端点。

示例 Flask 服务无认证，请在隔离测试环境中运行。

<a id="1-start-the-codec-service"></a>

## 启动编解码服务

在本机的新目录中创建环境：

```bash
python3 -m venv .venv
. .venv/bin/activate
python -m pip install Flask==3.1.0
```

以下代码保存为 `myapp.py`：

```python
import base64
from flask import Flask, request

app = Flask(__name__)


@app.route("/serde", methods=["POST", "GET"])
def serde():
    body = request.args if request.method == "GET" else request.get_json(force=True)
    payload64 = body["payload"]
    if request.method == "GET":
        payload64 += "=" * (-len(payload64) % 4)
        payload = base64.urlsafe_b64decode(payload64)
    else:
        payload = base64.b64decode(payload64)
    result = bytes(value ^ 122 for value in payload)
    # Raw Base64 bytes: do not JSON-encode this response.
    return base64.b64encode(result), 200, {"Content-Type": "text/plain"}

```

如果 EMQX 和 Flask 直接运行在同一台主机上，在终端 A 启动 Flask，使其监听回环地址：

```bash
flask --app myapp run --host 127.0.0.1 --port 9500
```

如果 EMQX 运行在容器中，请将 Flask 的 `--host` 设为该容器可访问的私有接口地址。如果 Flask 运行在同一隔离网络中的另一个容器里，请在 Flask 容器内使用 `--host 0.0.0.0`，注册编解码器时使用该容器的服务主机名。填写的地址以 EMQX 容器能否访问为准。

保持进程运行。此开发服务只用于验证示例。正式部署时，应单独部署编解码服务并管理其可用性。

<a id="2-register-the-http-codec"></a>

## 注册 HTTP 编解码器

进入 **Smart Data Hub** -> **Schema Registry** -> **内部 Schema** -> **创建**，填写：

| 字段 | 值 |
| --- | --- |
| **名称** | `myhttp` |
| **类型** | **外部 HTTP** |
| **URL** | EMQX 和 Flask 直接运行在同一主机时使用 `http://127.0.0.1:9500/serde`。其他部署方式使用 EMQX 可访问的端点。 |
| **请求方法** | **POST** |

创建 Schema。本例使用 POST；GET 的要求参见下文。

<a id="3-call-the-codec-from-a-rule"></a>

## 从规则调用编解码器

在 Dashboard 中进入**数据集成** -> **规则** -> **创建**。将**规则 ID** 设为 `http_codec_roundtrip`，输入：

```sql
SELECT
  schema_encode('myhttp', payload) AS encoded,
  schema_decode('myhttp', encoded) AS decoded
FROM "t/external_http"
```

该规则调用 HTTP 服务两次，先编码输入，再解码第一次的输出。添加**重新发布**动作，主题为 `external_http/out`，消息内容为 `${.}`，QoS 为 `0`，Retain 为 `false`，启用直接投递。保存规则。

<a id="4-verify-the-round-trip"></a>

## 验证往返转换

在终端 B 订阅并等待确认：

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i http-codec-sub -t external_http/out
```

在终端 C 发布：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -i http-codec-pub -t t/external_http -m hello
```

订阅者应在 `external_http/out` 上收到：

```json
{"encoded":"\u0012\u001f\u0016\u0016\u0015","decoded":"hello"}
```

核对两个字段。`encoded` 显示第一次异或处理的结果，`decoded` 应恢复原文 `hello`。类似 `` 的序列是异或结果中控制字符的 JSON 转义形式。编解码服务的 HTTP 响应则用 Base64 传输这些字节。如果规则失败，请查看规则错误和 HTTP 服务的请求日志。

## 外部 HTTP API 规范

服务通过同一个端点处理 `schema_encode` 和 `schema_decode`。

| 字段 | 含义 |
| --- | --- |
| `payload` | 传入函数的值的 Base64 表示。 |
| `type` | `encode` 或 `decode`。 |
| `schema_name` | EMQX 中外部 HTTP Schema 的名称。 |
| `opts` | 按配置原样传入的选项字符串。 |

默认使用 **POST**，以 JSON 作为请求体，`payload` 使用标准 Base64。**GET** 将这些字段放入查询参数，`payload` 使用 URL 安全的 Base64，且不带填充字符。原 URL 查询参数保持原样，编解码字段附加其后。

成功响应必须返回 HTTP **200**，并在响应体中直接包含 Base64 结果。请勿加 JSON 引号，也不要将结果包装成 JSON 对象。

## 配置参考

| 字段 | 必填 | 用途 |
| --- | --- | --- |
| **名称** | 是 | 规则函数引用的唯一 Schema 名称。 |
| **类型** | 是 | **外部 HTTP**。 |
| **URL** | 是 | 完整的服务端点。 |
| **请求方法** | 是 | 默认 **POST**。服务要求查询参数时使用 **GET**。 |
| **参数** | 否 | 作为 `opts` 发送的选项字符串。 |
| **请求头** | 否 | 默认提供 `content-type: application/json`，可按服务要求添加认证请求头。 |
| **启用 TLS** | 否 | TLS 端点需要开启。参见[出站 TLS](../../tls/index.md#出站-tls)。 |

## 排查和清理

| 现象 | 排查方法 |
| --- | --- |
| 连接失败 | 从 EMQX 所在节点或容器检查 URL 的 DNS 解析和网络连通性。 |
| 服务端解码失败 | 确认按 POST 或 GET 的 Base64 规则解码，GET 省略填充。 |
| EMQX 拒绝响应 | 返回 HTTP 200，响应体直接填写 Base64 字符串。 |
| 没有收到 MQTT 结果 | 检查订阅是否已就绪、输入主题是否匹配，以及重新发布动作是否使用 `${.}`。 |

停止订阅者。在**数据集成** -> **规则**中停用 `http_codec_roundtrip` 以保留配置，或在不用时删除。删除 `myhttp` 前，请确认没有规则或转换引用它，包括已停用但保留的示例规则。如果没有其他配置依赖示例服务，可按 Ctrl+C 停止 Flask。外部编解码服务不可用时，依赖它的消息处理可能失败。生产流量接入前，请验证失败行为。
