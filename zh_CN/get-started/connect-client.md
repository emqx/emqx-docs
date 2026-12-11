---
description: "使用 MQTTX CLI 连接本地 EMQX 服务端并验证连接。"
---

# 连接 MQTT 客户端

使用 MQTTX CLI 连接本地 EMQX，并确认连接成功。连接成功只说明客户端已接入服务端。要验证主题权限或消息投递，请继续[发布和订阅消息](publish-subscribe.md)。

## 前提条件

- 完成[快速开始](quick-start.md)，安装 MQTTX CLI，并保持本地 EMQX 服务端运行。
- 按 Ctrl+C 停止之前的测试订阅者。

本示例沿用快速开始中的临时节点，该节点接受无凭据的本地 MQTT 连接。完成基础练习后，再为本地节点配置认证。如果连接的是已配置安全策略的部署，请使用该部署要求的凭据和 TLS 设置。

## 连接设置

| 设置 | 值 | CLI 选项 |
| --- | --- | --- |
| 服务端地址 | `127.0.0.1` | `-h 127.0.0.1` |
| 主机端口 | `1883` | `-p 1883` |
| 传输方式 | MQTT over TCP，不使用 TLS | `-l mqtt` |
| MQTT 版本 | MQTT 5.0 | `-V 5.0` |
| 客户端 ID | `docs-connect` | `-i docs-connect` |
| 用户名和密码 | 本地测试节点无需提供 | 省略凭据选项 |

如果在快速开始中更改了 MQTT 主机端口，请替换 `1883`。在本机终端执行命令，容器内的 `127.0.0.1` 指向该容器自身。

有关传输方式、客户端 ID、认证、TLS 和 Keep Alive，请参见 [MQTT 连接设置](../develop/mqtt/basics.md#mqtt-连接设置)。

## 连接并验证

1. 在本机运行以下命令：

   ```bash
   mqttx conn -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-connect
   ```

2. 等待 MQTTX 显示 **Connected**。如果连接失败，请参见[连接和投递排查](../develop/clients/test-clients.md#未收到消息时如何排查)。
3. 可选：打开 EMQX Dashboard，进入**监控** -> **客户端**。保持 CLI 客户端连接，在列表中查找客户端 ID `docs-connect`，确认客户端连接到了预期的服务端。
4. 按 Ctrl+C 断开此客户端，再开始使用独立的发布和订阅客户端。

## 下一步

使用两个客户端[发布和订阅消息](publish-subscribe.md)，检查实际收到的内容。

可以使用 [MQTTX Desktop](../develop/clients/test-clients.md#使用-mqttx-desktop-测试) 在图形界面中测试，也可以使用 [MQTTX Web](../develop/clients/test-clients.md#使用-mqttx-web-测试) 在浏览器中测试。后者需要可访问的 WebSocket 监听器，并受浏览器安全策略限制。

如需使用客户端库接入应用，请参见[连接到 EMQX](../develop/connect-emqx/introduction.md)。
