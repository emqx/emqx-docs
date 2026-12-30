---
description: "使用 MQTTX CLI 在本地 EMQX 上以 QoS 1 发布和订阅 JSON 消息，并验证投递结果。"
---

# 发布和订阅消息

在[快速开始](quick-start.md)的基础上，换一个主题，用不同的客户端 ID，以 QoS 1 发布并接收一条 JSON 消息。本练习沿用在[连接 MQTT 客户端](connect-client.md)中已验证的连接。

## 前提条件

- 完成[连接 MQTT 客户端](connect-client.md)，保持本地 EMQX 运行。如果 `docs-connect` 还处于连接状态，按 Ctrl+C 断开。
- 准备两个终端窗口，使用快速开始中安装的 MQTTX CLI。在本机终端运行命令。

以下命令使用 `127.0.0.1:1883`。如果之前更改了 MQTT 主机端口，请在两条命令中都替换 `1883`。本地节点接受无凭据的连接，可以先完成练习，再配置认证和主题权限。

## 订阅主题

两个客户端都通过 TCP（`-l mqtt`）使用 MQTT 5.0（`-V 5.0`）。`-t` 指定主题，`-i` 为每个客户端指定不同的 ID，避免一个客户端连接时将另一个挤下线。

1. 在终端 1 订阅 `docs/test`：

   ```bash
   mqttx sub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-reader -t docs/test -q 1 -v
   ```

   `-q 1` 请求订阅 QoS 1，`-v` 让接收输出包含主题。

2. 等待 MQTTX 确认连接和订阅均成功。保持终端 1 运行，再开始发布。

## 发布消息

1. 在终端 2 向同一主题发布消息：

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-writer -t docs/test -q 1 -m '{"message":"hello-001"}'
   ```

   `-q 1` 指定发布 QoS 1，`-m` 指定消息正文。

2. 返回终端 1 检查是否收到消息。连接成功或发布命令执行完毕，都无法证明消息已送达订阅者。

## 验证消息投递

1. 确认终端 1 显示主题 `docs/test` 和以下正文：

   ```json
   {"message":"hello-001"}
   ```

2. 如需再次测试，在终端 2 发送不同的正文，例如 `{"message":"hello-002"}`。保持订阅者运行，确认终端 1 收到新值。
3. 验证完成后，在终端 1 按 Ctrl+C 停止订阅者。保持服务端运行以继续练习，学完后按[快速开始中的清理步骤](quick-start.md#清理环境)移除临时容器。

示例命令未请求保留会话，也未发布保留消息，因此不会主动留下离线会话或主题的保留消息。

## 未收到消息时如何排查

| 现象 | 排查方法 |
| --- | --- |
| 连接失败 | 确认主机和 MQTT 端口与连接练习一致，并按[快速开始中的排查步骤](quick-start.md#未收到消息时如何排查)检查服务端是否已启动。 |
| 一个客户端连接时，另一个客户端断开 | 为订阅者使用 `docs-reader`，为发布者使用 `docs-writer`。重新启动订阅者，确认订阅成功后再发布。 |
| 订阅失败 | 查看订阅错误。如果已启用主题访问控制，检查订阅者是否有权订阅 `docs/test`。参见[授权](../develop/authorization/index.md)。 |
| 已连接，但未收到消息 | 保持终端 1 运行，确认订阅成功后再次发布。检查两条命令的主机、端口和主题 `docs/test` 是否完全一致，再核对收到的正文。 |

如遇其他问题，请参见[连接和投递排查](../develop/clients/test-clients.md#未收到消息时如何排查)。

## 下一步

[使用主题和通配符](topics-and-wildcards.md)，用一条订阅接收多个相关主题的消息。

若要在图形界面或浏览器中测试，请参见 [MQTTX Desktop](../develop/clients/test-clients.md#使用-mqttx-desktop-测试)、[MQTTX Web](../develop/clients/test-clients.md#使用-mqttx-web-测试) 或 [Dashboard WebSocket 客户端](../develop/clients/test-clients.md#使用-dashboard-websocket-客户端测试)。
