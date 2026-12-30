---
description: "配置 MQTT 客户端的 CA 信任、主机名验证和客户端证书，并验证 TLS 连接和消息投递。"
---

# 配置 MQTT 客户端的 TLS 连接

根据下列清单设置 MQTT 客户端，再参考相应语言的 SDK 示例，验证证书信任和消息投递。如果服务端端点尚未配置，请先[启用 TLS](enable.md)。

## 连接设置

如果监听器不要求客户端证书，请使用单向 TLS 认证一列。单向认证时，客户端验证服务端证书。双向认证时，EMQX 也要验证客户端证书，因此客户端需提供自己的证书和私钥。具体选项名取决于客户端库。

| 客户端设置 | 单向 TLS 认证 | 双向 TLS 认证 |
| --- | --- | --- |
| 传输方式和端口 | MQTT over TLS，通常使用 `8883` | 同左 |
| 主机名 | 服务端证书 SAN 中的 DNS 名称或 IP 地址 | 同左 |
| 受信任的 CA | 用于验证服务端证书链的 CA 证书包 | 同左 |
| 证书和主机名验证 | 启用 | 启用 |
| 客户端证书和私钥 | TLS 无此要求 | EMQX 强制验证客户端证书时必填 |
| MQTT 用户名和密码 | EMQX 配置了密码认证时提供 | MQTT 认证要求凭据时仍需提供 |

浏览器应用请使用 [WSS](../connect-emqx/mqtt-over-websocket.md)。浏览器使用自身或操作系统的信任设置。浏览器中的 JavaScript 通常无法像 Node.js 一样直接提供任意 CA 文件或客户端私钥。

## 各语言配置示例

选择对应语言的示例，按上表通过 SDK 的 TLS 选项配置连接。

| 语言 | 示例 | TLS 配置要点 |
| --- | --- | --- |
| Python | [Paho Python](../connect-emqx/python.md) | 在 `connect()` 前调用 `tls_set()`，保持主机名验证开启。 |
| JavaScript / Node.js | [MQTT.js](../connect-emqx/javascript.md) | 使用 `mqtts://`，配置 CA 信任，并按需提供 `cert` 和 `key`。保持无效证书拒绝机制开启。 |
| Java | [Paho Java](../connect-emqx/java.md) | 为所用的 Paho 库配置 SSL Socket Factory 和信任库。 |
| Go | [Paho Go](../connect-emqx/go.md) | 为 `tls.Config` 配置受信任的根 CA，并按需提供客户端证书和私钥。 |
| C | [Paho C](../connect-emqx/c.md) | 编译时启用 TLS 支持，并配置客户端库的 SSL 选项。 |

有关其他语言和平台，请参见 [MQTT-Client-Examples](https://github.com/emqx/MQTT-Client-Examples) 仓库中的示例项目。使用外部项目之前，请调整凭据和依赖版本，并确认 TLS 设置。

- [Android](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-Android)
- [Csharp-MqttNet](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-Csharp-MqttNet)
- [ESP32](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-ESP32)
- [ESP8266](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-ESP8266)
- [Electron](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-Electron)
- [Flutter](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-Flutter)
- [Go](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-Go)
- [Java](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-Java)
- [PHP](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-PHP)
- [Qt](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-Qt)
- [SpringBoot](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-SpringBoot)
- [Vue.js](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-Vue.js)
- [swift](https://github.com/emqx/MQTT-Client-Examples/tree/master/mqtt-client-swift)

## 验证证书信任和消息投递

1. 使用预期的主机名和 CA 证书包连接。
2. 订阅一个测试主题并等待订阅成功。
3. 发布一条内容可辨认的消息，确认订阅者收到了该消息。
4. 改用不受信任的 CA 或与证书不匹配的主机名重新连接，确认 TLS 连接失败。
5. 如果要求双向 TLS 认证，再尝试不提供客户端证书，确认 TLS 连接失败。

可用 [MQTTX TLS 命令](enable.md#验证消息收发)单独验证服务端配置，排除应用代码的影响。如果只在关闭证书验证后才能连接，请继续排查证书和信任设置。
