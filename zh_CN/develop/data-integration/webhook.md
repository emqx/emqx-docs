---
description: "使用 Webhook 将 MQTT 消息和客户端事件发送到 HTTP 端点，无需编写规则 SQL。"
---

# 使用 Webhook 转发消息和事件

使用 Webhook，可在不编写规则 SQL 的情况下将 MQTT 消息和客户端事件发送到 HTTP 端点。如需显式筛选、转换或自定义请求体，请使用 [HTTP Sink](data-bridge-webhook.md)。

## 前提条件

- 准备可访问 Dashboard 的 EMQX 实例。
- 准备一个 EMQX 可访问、能够接收 JSON `POST` 请求的 HTTP 端点。如需临时接收服务，参见[启动接收服务](data-bridge-webhook.md#启动接收服务)。
- 使用 MQTTX CLI 或其他 MQTT 客户端连接此 EMQX 实例。

本例复用 HTTP 教程中的隔离 Docker 环境。接收端点为 `http://http-receiver:8080/events`，主机上的 MQTT 客户端通过 `127.0.0.1:1883` 连接 EMQX。如果使用其他部署，请替换两个地址。Webhook URL 中的 `localhost` 指 EMQX 所在节点。

<a id="1-create-a-webhook"></a>

## 创建 Webhook

在 Dashboard 中进入**数据集成** -> **Webhook** -> **创建 Webhook**。

1. 将**名称**设为 `docs_webhook`。
2. 将**请求方法**设为 `POST`，**URL** 设为 `http://http-receiver:8080/events`。
3. 在此次隔离测试中选择**所有消息和事件**。在实际部署中，只选择所需的消息和事件类型，并配置消息主题过滤器以控制流量。
4. 根据目标端点的要求添加查询参数或请求头。临时接收服务无需认证，也无需自定义查询参数。
5. 点击 URL 旁的**测试**验证连通性，然后点击**保存**。

连通性测试通过后，还需触发所需的事件并检查接收端记录。

<a id="2-trigger-and-verify-an-event"></a>

## 触发并验证事件

在本机运行：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-webhook-pub -t docs/webhook -m '{"event_id":"webhook-001"}'
docker logs docs-di-http
```

在日志中查找发往 `/events` 的请求，确认请求体包含以下内容。

- `event` 为 `message.publish`。
- `clientid` 为 `docs-webhook-pub`。
- `topic` 为 `docs/webhook`。
- `payload` 包含 MQTT 消息正文中的 `webhook-001`。

转发事件中的 `payload` 可能是包含原始 MQTT 正文的 JSON **字符串**。如需读取内部字段，请在接收端解析。其他选中的消息或客户端事件也可能发起请求，具体数量取决于客户端活动和订阅。请按事件类型和事件 ID 核对目标事件。

## 选择要转发的事件

| 事件类别 | 示例 | 配置说明 |
| --- | --- | --- |
| 消息生命周期 | 发布、投递、确认、转发或丢弃、投递丢弃 | 使用消息主题过滤器。各事件对应 MQTT 投递的不同阶段。 |
| 客户端连接 | 连接、断开、连接确认 | 执行一条发布命令也可能触发客户端连接和断开事件。 |
| 授权 | 授权检查结果 | 若需记录权限检查，请选择授权事件。 |
| 会话 | 订阅完成和取消订阅完成 | 通过客户端执行订阅或取消订阅来触发。 |

各事件的字段参见[事件和字段参考](rule-sql-events-and-fields.md)。不同事件提供的 `topic`、`payload` 和时间戳字段可能不同。

## 对 HTTP 请求进行认证

从 EMQX 6.0.4 起，Webhook 支持 OAuth2 客户端凭据。请从目标服务或授权服务器获取令牌 URL、客户端凭据及允许的权限范围，然后在 Webhook 中启用 **OAuth2 客户端凭据**。

令牌请求、响应、超时和 TLS 设置见 [HTTP OAuth2 配置](data-bridge-webhook.md#使用-oauth2-保护请求)。如需请求多个权限范围，请使用授权服务器要求的空格分隔字符串。启用 OAuth2 时，请勿再单独配置 `Authorization` 请求头。令牌端点必须接受表单字段形式的凭据。该流程不支持 HTTP Basic 客户端认证。

请分别为目标端点和令牌端点配置 TLS，并将密钥填入凭据字段，避免放入 URL 或消息正文模板。

## 排查

| 现象 | 排查方法 |
| --- | --- |
| 连通性测试失败 | 检查 EMQX 看到的地址、DNS、端口、网络、TLS 和凭据。 |
| 测试通过，但缺少预期事件 | 检查 Webhook 是否启用、选中的事件类型和主题过滤器，以及客户端连接的 EMQX 实例。 |
| 请求多于预期 | 逐条查看 `event`，按需缩小事件范围。 |
| 目标拒绝请求或重复处理 | 检查目标返回的状态码与正文，并参见[投递确认范围](delivery.md#投递确认范围)。需要去重时，请提供业务事件 ID。 |

## 清理

进入**数据集成** -> **Webhook**，删除 `docs_webhook`。只有其他练习均不再使用临时接收服务时，才移除它。参见 [HTTP Sink 练习的清理步骤](data-bridge-webhook.md#清理)。
