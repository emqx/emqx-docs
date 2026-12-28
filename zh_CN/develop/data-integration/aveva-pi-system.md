# 将 MQTT 数据写入 AVEVA PI System

使用 HTTP Server Sink 将 MQTT 遥测数据以开放消息格式（Open Message Format，OMF）发送到 PI Web API。规则提取测量值并转换时间戳格式，PI Web API 将数据写入 PI Data Archive。

如果已使用 PI Connector for MQTT 采集 Sparkplug 数据，请参见[将 PI Connector for MQTT 连接到 EMQX](../connect-emqx/aveva-pi-system.md)。

## 前提条件

- 准备已启用 OMF Services 的 PI Web API，并为其配置目标 AF 数据库和 PI Data Archive。本例使用 OMF 1.2 和基于 HTTPS 的 Basic 认证，请确认部署支持这两项设置。
- 准备有权注册 OMF 类型和容器并写入数据的 PI Web API 账号。在生产环境中，仅授予 Sink 所用账号持续写入所需的权限。
- 确认所有 EMQX 节点均可访问 PI Web API 并信任其 TLS 证书。
- 准备 MQTTX CLI 等 MQTT 客户端，并获得向 `sensors/pi` 发布消息的权限。

## 注册 OMF 类型和容器

先发送 Type 消息，定义带时间戳的数值测量，再发送 Container 消息，为该测量注册写入目标。在发送 Data 消息前注册一次即可。替换示例中的主机名和用户名。curl 会提示输入账号密码。如果 PI Web API 使用私有 CA，请在 curl 命令中添加 `--cacert /path/to/ca.pem`。

```bash
PI_OMF_URL='https://pi-web-api.example.com/piwebapi/omf'
PI_USER='pi-writer'

send_omf() {
  curl --fail-with-body --user "$PI_USER" --request POST "$PI_OMF_URL" \
    --header 'Content-Type: application/json' \
    --header 'X-Requested-With: XMLHttpRequest' \
    --header 'omfversion: 1.2' \
    --header 'action: create' \
    --header 'messageformat: json' \
    --header "messagetype: $1" \
    --data "$2"
}

send_omf type '[{"id":"emqx-sensor-type","classification":"dynamic","type":"object","properties":{"timestamp":{"type":"string","format":"date-time","isindex":true},"value":{"type":"number"}}}]'
send_omf container '[{"id":"sensor-001-temperature","typeid":"emqx-sensor-type"}]'
```

继续前，检查两个请求的 HTTP 状态码和响应正文。如果 PI Web API 报告 OMF 处理错误，请先解决错误，再发送 Data 消息。在 PI System Explorer 中确认已创建类型以及 `sensor-001-temperature` 的写入目标。请参见 [AVEVA 的 OMF Type 示例](https://docs.aveva.com/bundle/omf-with-pi-web-api/page/1017370.html)和 [OMF 事件响应](https://docs.aveva.com/bundle/omf-with-pi-web-api/page/1016901.html)。

## 创建 HTTP 连接器

1. 在 EMQX Dashboard 中进入**数据集成** -> **连接器**，点击**创建**并选择 **HTTP Server**。
2. 将连接器命名为 `aveva_pi_connector`，将 **URL** 设为 PI Web API 的基础地址，例如 `https://pi-web-api.example.com`。
3. 启用 TLS，并按需配置受信任的 CA。在**请求头**中添加 `Authorization`，值为 `Basic <base64-encoded-credentials>`，其中编码部分为 PI Web API 账号的 `username:password` 经 Base64 编码后的值。
4. 点击**测试连接**。测试通过后，点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器状态为**已连接**。

## 创建规则和 Sink

1. 进入**数据集成** -> **规则**，使用以下 SQL 创建规则。规则将 EMQX 的毫秒时间戳转换为 UTC 日期时间字符串，并将示例限定在已注册的容器。

   ```sql
   SELECT
     payload.sensor_id AS container_id,
     payload.value AS value,
     format_date('millisecond', 'Z', '%Y-%m-%dT%H:%M:%S.%3N%:z', timestamp) AS observed_at
   FROM "sensors/pi"
   WHERE payload.sensor_id = 'sensor-001-temperature' AND is_num(payload.value)
   ```

2. 添加 **HTTP Server** 动作，选择 `aveva_pi_connector`，将**请求方法**设为 `POST`，将 **URL 路径**设为 `/piwebapi/omf`。
3. 配置以下请求头。

   | 请求头 | 值 |
   | --- | --- |
   | `Content-Type` | `application/json` |
   | `X-Requested-With` | `XMLHttpRequest` |
   | `omfversion` | `1.2` |
   | `action` | `create` |
   | `messageformat` | `json` |
   | `messagetype` | `data` |

4. 将**请求体**设为以下模板，然后创建 Sink 并保存规则。

   ```json
   [{"containerid":"${container_id}","values":[{"timestamp":"${observed_at}","value":${value}}]}]
   ```

## 发布并验证

发布测试消息。请按实际部署调整服务端地址、端口、TLS 和认证选项。

```bash
mqttx pub -h localhost -p 1883 -t sensors/pi \
  -m '{"sensor_id":"sensor-001-temperature","value":23.5}'
```

在 PI System Explorer、PI Vision 或 PI DataLink 中确认，与 `sensor-001-temperature` 关联的 PI 点已收到值 `23.5` 和预期的 UTC 时间戳。如果未写入数据，请检查规则和 Sink 指标、OMF 请求的响应以及 PI Web API 中注册的容器 ID。

## 按需调整集成

- 要写入更多传感器的数据，请先注册各自的容器，再调整规则以选择对应的容器 ID 和数值。一条消息包含多个读数时，可以使用多条规则，或构造包含多个条目的 Data 消息。
- 要使用设备的测量时间，请用消息载荷中经过验证的 ISO 8601 时间戳替换服务端时间戳。
- 请求构造见 [HTTP 请求模板](data-bridge-webhook.md#使用规则结果构造请求)。重试、缓冲和备选动作见[投递和失败处理](delivery.md)。
