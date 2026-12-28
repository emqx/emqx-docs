---
description: "通过 EMQX 连接器、Sink 和规则将 MQTT 消息转发到 HTTP 端点，并在接收端验证请求。"
---

# 将 MQTT 消息发送到 HTTP Server

创建规则，将 MQTT 消息正文通过 POST 请求发送给 HTTP 服务，再根据事件 ID 在接收端验证投递。

**验证环境**：macOS ARM64 主机上的 Docker、EMQX 企业版 6.3.1、MQTTX CLI 1.13.0 和 Python 3.13.7。原示例在 Dashboard 中创建了连接器、Sink 和规则，并在 HTTP 端点验证了两条不同的消息。

只需转发消息或事件，无需编写规则 SQL 时，可以使用 [Webhook](webhook.md)。

## 前提条件

准备可运行 Linux 容器的 Docker、[MQTTX CLI](https://mqttx.app/zh/docs/cli/downloading-and-installation) 和 EMQX Dashboard 访问权限。用 `mqttx --version` 确认客户端已安装。本例使用 JSON 正文和临时 HTTP 接收服务。连接实际服务时，请使用其可访问的 URL、认证方式和 HTTPS 设置。

数据集成教程共用一个测试环境，其中 Docker 网络名为 `emqx-integration-network`，EMQX 容器名为 `emqx-integration`。如果该网络已存在，且 EMQX 容器正在该网络中运行，可以直接复用，继续[启动接收服务](#启动接收服务)。否则，请按下方步骤搭建共享测试环境。

如果[快速开始](../../get-started/quick-start.md)中的 `emqx-quickstart` 仍在运行，请先停止该容器，释放 `1883` 和 `18083`：

```bash
docker stop emqx-quickstart
```

停止容器会保留原数据和 MQTT 练习中的认证配置。本练习使用独立的 MQTT 服务端，结束后可以重新启动快速开始中的容器。如果端口被其他服务占用，请先处理冲突。

如果共享 Docker 网络尚未创建，请在本机执行以下命令：

```bash
docker network create emqx-integration-network
```

如果此前已在该网络中创建 `emqx-integration` 容器，且容器目前处于停止状态，请直接启动已有容器：

```bash
docker start emqx-integration
```

如果容器尚未创建，请在共享网络中创建容器：

```bash
docker run -d --name emqx-integration --network emqx-integration-network --hostname docs-di.emqx.local -e EMQX_NODE_NAME=emqx@docs-di.emqx.local -e EMQX_SECURITY_PROFILE=legacy -p 127.0.0.1:1883:1883 -p 127.0.0.1:18083:18083 emqx/emqx-enterprise:6.3.1
```

检查 EMQX 是否已启动：

```bash
docker exec emqx-integration emqx ctl status
```

等待状态显示 **is started**。打开 [Dashboard](http://127.0.0.1:18083)。如果是新实例，使用 `admin` 和 `public` 登录，并按提示修改密码。`legacy` 安全配置方案允许匿名 MQTT 连接，此环境仅限本地试用。

<a id="1-start-a-receiving-service"></a>

## 启动接收服务

在本机创建一个新目录，将以下内容保存为 `http_receiver.py`：

```python
import json
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer


class Receiver(BaseHTTPRequestHandler):
    def do_POST(self):
        body = self.rfile.read(int(self.headers.get("Content-Length", "0")))
        try:
            message = json.loads(body)
        except (UnicodeDecodeError, json.JSONDecodeError):
            self.send_error(400, "Expected JSON")
            return
        print(json.dumps({"path": self.path, "body": message}), flush=True)
        self.send_response(200)
        self.send_header("Content-Type", "application/json")
        self.end_headers()
        self.wfile.write(b'{"received":true}')


ThreadingHTTPServer(("0.0.0.0", 8080), Receiver).serve_forever()
```

在该目录中运行以下命令，启动接收服务。无需安装第三方 Python 包。

```bash
docker run -d --name docs-di-http --network emqx-integration-network --network-alias http-receiver -v "$PWD/http_receiver.py:/app/http_receiver.py:ro" python:3.13.7-alpine python /app/http_receiver.py
```

接收服务监听容器内的端口，且未将端口映射到主机。EMQX 通过共享 Docker 网络访问它。该服务将请求打印到日志中，供本练习验证投递。

<a id="2-create-the-http-connector"></a>

## 创建 HTTP 连接器

1. 进入**数据集成** -> **连接器**。如果列表为空，直接选择 **HTTP 服务**卡片。如果已有连接器，则点击**创建**，选择 **HTTP 服务**，再点击**下一步**。填写以下配置。

   | 字段 | 值 |
   | --- | --- |
   | **连接器名称** | `docs_http` |
   | **URL** | `http://http-receiver:8080` |
   | **请求头** | `content-type: application/json` |
   | **OAuth2 客户端凭据** | 本练习中关闭。 |
   | **启用 TLS** | 本练习中关闭。 |

2. 点击**测试连接**，确认通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认 `docs_http` 已连接。

如果使用其他部署，请将 URL 替换为各 EMQX 节点都能访问的地址。连接器 URL 中的 `localhost` 指运行 EMQX 的节点或容器。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**数据集成** -> **规则** -> **创建**。将**规则 ID** 设为 `docs_http_rule`，输入以下 SQL：

   ```sql
   SELECT payload
   FROM "docs/http"
   ```

2. 点击**添加动作**。将**动作类型**设为 **HTTP 服务**，保留**动作**为**创建动作**。填写：

   | 字段 | 值 |
   | --- | --- |
   | **名称** | `docs_http_sink` |
   | **连接器** | `docs_http` |
   | **URL 路径** | `/messages` |
   | **请求方法** | `POST` |
   | **请求体** | `${payload}` |
   | **请求头** | `content-type: application/json` |

3. 在动作表单中点击**创建**。确认**动作输出**中出现 `docs_http_sink`，再在规则主页面点击**保存**。

   实际请求的 URL 为 `http://http-receiver:8080/messages`。`${payload}` 将规则选出的 MQTT 正文直接用作请求体。此接收服务要求正文是有效的 JSON。

<a id="4-publish-and-verify-receipt"></a>

## 发布并验证接收结果

1. 在本机执行：

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-integration-pub -t docs/http -m '{"event_id":"http-001","temperature":21.5}'
   docker logs docs-di-http
   ```

   在日志中查找路径和事件 ID 均匹配的请求：

   ```json
   {"path":"/messages","body":{"event_id":"http-001","temperature":21.5}}
   ```

2. 再发送一条包含不同事件 ID 的消息，以便和旧日志中的记录区分：

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-integration-pub -t docs/http -m '{"event_id":"http-002","temperature":21.5}'
   docker logs docs-di-http
   ```

   查看是否出现一条发往 `/messages`、包含 `http-002` 和 `21.5` 的新请求。异步投递可能需要几秒，可再次查看日志。在 Dashboard 中打开 `docs_http_rule`，可检查匹配计数和动作成功计数。以接收服务收到的匹配请求为验收依据。本练习中，HTTP `200` 表示接收服务已解析并打印 JSON。其他业务系统是否写入成功，要另行验证。

## 未收到请求时如何排查

从 EMQX 6.3.3 起，HTTP 502、504 和 DNS 解析暂时失败均属于可恢复错误，动作缓冲区可以重试。在异步查询模式下，缓冲区按 `resume_interval` 和 `request_ttl` 控制可恢复 HTTP 错误的重试。使用 OAuth2 客户端凭据时，HTTP 401 会触发一次令牌刷新和重试，已配置的 HTTP 重试次数不会因此重置。

| 现象 | 排查方法 |
| --- | --- |
| 连接器断开 | 检查接收服务容器、DNS 和网络、URL、端口、认证及 TLS。 |
| 已连接但没有请求 | 检查规则是否启用、主题是否为 `docs/http`、Sink 是否绑定，以及动作的失败和排队计数。 |
| 接收服务返回 HTTP 400 | 确认 MQTT 正文为 JSON，且 `${payload}` 外没有额外的字符串引号。 |
| 实际服务返回 HTTP 401 或 403 | 检查必填请求头、令牌范围，以及目标服务是否接受当前认证方式。 |
| 请求重复或超时 | 检查目标端延迟、请求 TTL 和重试行为。目标端需要去重时，可使用业务事件 ID。 |

## 使用规则结果构造请求

在连接器 URL 中设置协议、主机和端口。对每条规则结果，EMQX 渲染 URL 路径中的占位符，并拼接连接器路径和 Sink 的 **URL 路径**。EMQX 还会渲染请求头名称、请求头值和 Sink 的**请求体**。动作中设置的同名请求头会覆盖连接器中的请求头。

例如，目标服务按客户端 ID 路由请求时，先在规则中选取模板引用的字段。

```sql
SELECT clientid, qos, timestamp,
       json_encode(clientid) AS clientid_json,
       json_encode(topic) AS topic_json,
       json_encode(payload) AS payload_json
FROM "t/#"
```

为该服务配置以下 Sink 字段。

| Sink 字段 | 示例 |
| --- | --- |
| URL 路径 | `/devices/${clientid}/messages` |
| 请求头 | `content-type: application/json` 和 `x-mqtt-client: ${clientid}` |
| 请求体 | 下方 JSON 模板 |

```json
{
  "topic": ${topic_json},
  "payload": ${payload_json},
  "clientid": ${clientid_json},
  "qos": ${qos},
  "timestamp": ${timestamp}
}
```

此示例将 MQTT 正文作为 JSON 字符串发送。客户端 ID 应适合直接放入 URL 路径。规则将请求体中的字符串字段预先编码为 JSON。使用前文的本地接收服务测试时，请继续使用前文的固定路径和请求体。

## 使用 OAuth2 保护请求

从 EMQX 6.0.4 起，HTTP 连接器支持 OAuth2 客户端凭据。EMQX 获取并刷新令牌，然后向目标请求添加 `Authorization: Bearer <access_token>`。

在连接器中开启 **OAuth2 客户端凭据**并配置以下参数。

| 字段 | 说明 |
| --- | --- |
| **令牌端点** | 必填，填写不含用户信息的 HTTP(S) 令牌 URL。通过网络传输凭据时，请使用 HTTPS。 |
| **客户端 ID 和客户端密钥** | 由授权服务器向 EMQX 签发的凭据。 |
| **范围** | 可选，指定向授权服务器请求的权限范围。 |
| **令牌请求超时** | 默认为 5 秒。 |
| **启用 TLS** | 令牌端点的 TLS 设置，与目标 HTTP 服务的 TLS 设置分别配置。 |

EMQX 向令牌端点发送 HTTP `POST` 请求，内容类型为 `application/x-www-form-urlencoded`。令牌端点必须以表单字段形式接收 `grant_type=client_credentials`、`client_id`、`client_secret` 和可选的 `scope`。响应须为 HTTP `200`，且 JSON 正文须包含 `access_token`。如果另有 `token_type` 或 `expires_in`，前者必须为 `Bearer`，后者必须为正整数。该流程不支持通过 HTTP Basic 请求头向令牌端点提供客户端凭据。

启用 OAuth2 后，请勿在连接器或 Sink 中另加 `Authorization` 请求头，以免与 EMQX 自动生成的请求头冲突。无法获取令牌时，连接器健康检查会报告 `disconnected`。

使用配置文件时，将以下 `oauth2` 配置段放在 HTTP 连接器内，与 `url`、`headers` 和 `ssl` 同级。请替换令牌端点地址和客户端凭据。`oauth2` 内的 `ssl` 配置用于连接令牌端点。

```hocon
oauth2 {
    enable = true
    grant_type = client_credentials
    token_endpoint = "https://auth.example.com/oauth/token"
    client_id = "emqx-client"
    client_secret = "emqx-client-secret"
    scope = "messages.write"
    timeout = 5s
    ssl {
        enable = true
    }
}
```

## 清理

只移除自己创建的资源。如果只是复用本页来准备共享测试环境，请跳过以下 HTTP 专用步骤。

在 Dashboard 中先删除 `docs_http_rule`，再删除 `docs_http_sink`，最后删除不再使用的 `docs_http` 连接器。停止并移除本例的接收服务：

```bash
docker stop docs-di-http
docker rm docs-di-http
```

如果还要练习 [PostgreSQL](data-bridge-pgsql.md) 或 [Kafka](data-bridge-kafka.md) 集成，请保留 `emqx-integration` 和 `emqx-integration-network`。完成全部练习后，按各指南移除目标服务容器，再移除共享测试环境。下列命令会删除练习用 EMQX 的数据：

```bash
docker stop emqx-integration
docker rm -v emqx-integration
docker network rm emqx-integration-network
```

如果此前停止了快速开始中的容器，可以在端口 `1883` 和 `18083` 释放后重新启动：

```bash
docker start emqx-quickstart
```

不再需要时，可以删除本例创建的 `http_receiver.py`。

## 下一步

- [将数据写入 PostgreSQL](data-bridge-pgsql.md)，或[在 EMQX 和 Kafka 之间传输消息](data-bridge-kafka.md)。
- [选择其他集成](data-bridges.md)。
- [筛选和转换规则输出](rule-get-started.md)。
- [了解重试、缓冲和备选动作](delivery.md)。
- [使用 Webhook 转发事件](webhook.md)。
