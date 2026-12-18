---
description: "查阅 MQTT 服务集成的传输方式、客户端 ID、发布模板、Source 字段和投递确认范围。"
---

# MQTT 服务集成参考

本页介绍 MQTT 连接器的传输方式、客户端身份、发布属性和 Source 提供的字段。

## 连接要求

自 EMQX 6.3.3 起，连接器按 `retry_interval`（以秒为单位）配置的间隔重传 QoS 1 和 QoS 2 消息。早期版本的实际重传时间可能晚于配置的间隔。

连接器作为远端服务端的 MQTT 客户端，支持通过 TCP/TLS 使用 MQTT 3.1、3.1.1 和 5.0。连接器不支持 WebSocket 或 QUIC。

地址可以填写 `host:port`、`[IPv6]:port`、`mqtt://host:port` 或 `mqtts://host:port`，URI 形式也支持以方括号括起 IPv6 地址。省略端口时使用 `1883`。URI 仅用于解析地址。连接 TLS 监听器时，请单独启用 TLS。

请提供远端凭据，并选择服务端支持的 Keep Alive 值。增大连接池或启用双向集成前，请核对远端对连接数、会话、主题访问、共享订阅和 QoS 的限制。

## 连接池与客户端 ID 生成规则

一个连接器可以通过 MQTT 客户端连接池同时连接远端服务。连接池大小决定池中维护的客户端连接数，增加连接数可提高并发处理能力。

同一个 MQTT 服务端上的并发客户端 ID 必须唯一。EMQX 为集群内每条桥接连接生成唯一客户端 ID，格式为：

```bash
[Client ID Prefix]:{Connector Name}{8-digit Random String}:{Connection Sequence Number in the Pool}
```

例如，客户端 ID 前缀为 `myprefix`，连接器名为 `foo` 时，生成的 ID 可能是：

```bash
myprefix:foo2bd61c44:1
```

自 5.4.1 起，EMQX 对超过 23 字节的客户端 ID 使用哈希值，以符合长度限制。前缀或连接器名称过长时，生成的 ID 可能难以识别。自 5.7.1 起，处理方式如下。

- **没有前缀**：超过 23 字节的 ID 仍会映射到 23 字节的哈希空间。
- **前缀最多占 19 字节**：保留前缀，对 ID 的其余部分进行哈希，使总长度不超过 23 字节。
- **前缀占 20 字节或更多**：使用配置的前缀，不再尝试缩短客户端 ID。

## 配置静态客户端 ID

如果目标服务限制可使用的客户端 ID，可在配置连接器时为每个 EMQX 节点分配静态客户端 ID，并为各 ID 配置对应的用户名和密码。这适用于 Azure IoT Hubs 等要求每个设备使用独立凭据的场景。

1. 在**静态客户端 ID 条目**中点击**添加**，可根据需要为不同节点添加多个条目。
2. 填写以下字段：
   - **节点名称**：分配该客户端 ID 的节点，例如 `emqx@10.0.0.1`。
   - **客户端 ID**：固定 ID，例如 `device1`。可点击**添加**为同一节点配置多个 ID。
   - **用户名**：可选，与该客户端 ID 对应的认证用户名。
   - **密码**：可选，与该 ID 关联的认证凭据。按实际平台要求填写，例如 Azure IoT Hubs 的设备认证密钥。

   配置示例：

   | 节点 | 客户端 ID | 用户名（可选） | 密码（可选） |
   | --- | --- | --- | --- |
   | `emqx@10.0.0.1` | `clientid1` | `username1` | `secret1` |
   | | `clientid3` | | |
   | `emqx@10.0.0.2` | `clientid2` | `username2` | `secret2` |
   | `emqx@10.0.0.3` | `clientid4` | | |
   | | `clientid5` | | |

也可通过配置文件中的 `static_clientids` 为各节点单独指定客户端 ID。配置静态 ID 后，只启动使用这些 ID 的连接。`pool_size` 和 `clientid_prefix` 等动态客户端 ID 相关设置不会生效。

## 发布字段

| Sink 字段 | 说明 |
| --- | --- |
| **主题** | 固定主题名或模板，例如 `pub/${topic}`。渲染结果须为有效的发布主题。 |
| **QoS** | `0`、`1`、`2` 或引用规则结果的模板。远端服务须支持设置的 QoS。 |
| **Retain** | 布尔值或模板。例如，本地 MQTT 消息可使用 `${flags.retain}`。 |
| **消息内容** | `${payload}` 只转发消息正文。留空时转发规则选取的完整输出。 |

如需转发传入的 MQTT 5.0 发布属性，请在规则结果中包含 `pub_props`。`SELECT *` 已包含该字段。也可以从消息正文添加用户属性，例如：

```sql
SELECT *,
  map_put(concat('User-Property.', payload.extra_key), payload.extra_value, pub_props) AS pub_props
FROM "t/#"
```

## Source 字段和订阅选项

| 字段 | 含义 |
| --- | --- |
| `topic`、`server` | 原始主题和远端服务端地址。 |
| `payload`、`qos` | 收到的消息正文和 MQTT QoS。 |
| `retain` | 从上游收到的 Retain 标志。 |
| `pub_props` | MQTT 5.0 发布属性。 |
| `pub_props.User-Property-Pairs` | 键值对形式的用户属性。 |
| `pub_props.User-Property` | 对象形式的用户属性。 |
| `message_received_at` | 接收时间戳，以毫秒为单位。 |
| `id`、`dup` | 消息 ID 和重复标志。 |

Source 支持带 `+` 和 `#` 的订阅过滤器。EMQX 6.3.1 的 Dashboard 提供 QoS `0` 和 `1` 两个订阅选项。**No Local** 默认关闭，且仅适用于 MQTT 5.0。启用后可避免收到同一连接发布的消息，跨连接或跨服务端的循环仍需通过主题和规则设计避免。

**Retain As Published** 默认开启，且仅适用于 MQTT 5.0。如果需要把接收到的 Retain 标志传给本地重新发布动作，请使用 `${retain}`。`${flags.retain}` 属于本地 MQTT 消息输入，不能替代 Source 的 `${retain}`。

## 投递确认范围

自 EMQX 6.3.3 起，使用缓冲的 MQTT 发送请求会将连接级故障视为可恢复错误。连接器健康检查发送 `PINGREQ`，等待 `PINGRESP` 的最长时间为配置的健康检查超时的一半。

每条 MQTT 连接独立维护确认和会话状态。远端接收、EMQX Source 处理和本地订阅者收到消息是独立的环节。共享订阅可以分发消息，仍需考虑重复投递。参见[投递行为](delivery.md)，分别验证[发送](data-bridge-mqtt.md)和[接收](data-bridge-mqtt-receive.md)流程。
