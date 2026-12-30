---
description: "使用 MQTTX CLI、MQTTX Desktop、MQTTX Web 或 EMQX Dashboard 测试 MQTT 连接和消息投递。"
---

# 测试 MQTT 连接和消息收发

可以使用 MQTTX CLI、MQTTX Desktop 或浏览器客户端验证 MQTT 连接和消息投递。先连接订阅者，再用另一个客户端发布消息，最后核对收到的正文。通过这些测试，可以判断问题出在连接、权限还是应用的消息处理环节。

## 前提条件

启动[快速开始中的本地 EMQX 服务端](../../get-started/quick-start.md)，或向管理员获取服务端地址、监听器端口、凭据和主题权限。下面的命令使用 MQTTX CLI 1.13.0、MQTT 5.0 和本地地址 `127.0.0.1:1883`。请在本机终端执行命令，容器内的 `127.0.0.1` 指向该容器自身。

为发布者和订阅者设置不同的客户端 ID。多人共用同一个服务端时，可以在示例 ID 后加上个人标识或随机后缀以避免冲突。连接已配置安全策略的部署时，请使用该部署要求的凭据和 TLS 选项。

## 使用 MQTTX CLI 测试

运行示例前，请先安装 [MQTTX CLI](https://mqttx.app/zh/docs/cli/downloading-and-installation)。

### 验证连接

1. 在本机运行以下命令：

   ```bash
   mqttx conn -h 127.0.0.1 -p 1883 -V 5.0 -i cli-connect
   ```

2. 等待 MQTTX 显示 **Connected**。这一步只验证连接。如果连接失败，请参见[连接和投递排查](#未收到消息时如何排查)。
3. 可选：如果可以访问 EMQX Dashboard，在**监控** -> **客户端**中查找客户端 ID `cli-connect`，确认客户端连接到了预期的服务端。
4. 按 Ctrl+C 断开此客户端，再使用独立的发布和订阅客户端。

### 验证消息投递

1. 在终端 1 订阅，等待 MQTTX 确认连接和订阅均成功：

   ```bash
   mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i cli-subscriber \
     -t test/mqtt -q 1 -v
   ```

2. 保持终端 1 运行，在终端 2 发布一条内容可辨认的消息：

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i cli-publisher \
     -t test/mqtt -q 1 -m '{"message":"hello-001"}'
   ```

3. 确认终端 1 显示主题 `test/mqtt` 和正文 `{"message":"hello-001"}`。连接成功后，仍需以实际收到的消息为准。如果没有收到消息，请参见[连接和投递排查](#未收到消息时如何排查)。
4. 验证完成后，在终端 1 按 Ctrl+C 停止订阅者。

示例命令未请求保留会话，也未发布保留消息，因此不会主动留下离线会话或主题的保留消息。

有关其他 CLI 参数，请参见 MQTTX CLI 的[订阅](https://mqttx.app/zh/docs/cli/get-started#%E8%AE%A2%E9%98%85)和[发布](https://mqttx.app/zh/docs/cli/get-started#%E5%8F%91%E5%B8%83)说明。

## 使用 MQTTX Desktop 测试

安装 [MQTTX Desktop](https://mqttx.app/zh)，详见[安装指南](https://mqttx.app/zh/docs/downloading-and-installation)。以下步骤使用 MQTTX Desktop v1.13.1 和快速开始中的本地节点。截图中的界面为英文。

### 连接订阅者

1. 点击 **+** -> **新建连接**。
2. 配置本地测试连接：

   | 字段 | 值 |
   | --- | --- |
   | **名称**（Name） | `Test Subscriber` |
   | **客户端 ID**（Client ID） | `desktop-subscriber` |
   | **传输协议** | `mqtt://` |
   | **主机地址**（Host） | 将默认的 `broker.emqx.io` 替换为 `127.0.0.1` |
   | **端口**（Port） | `1883` |
   | **MQTT 版本**（MQTT Version） | `5.0` |
   | **SSL/TLS** | 本次本地测试中关闭 |
   | **自动重连**（Auto Reconnect） | 关闭 |

   如果更改过 MQTT 主机端口，请使用更改后的端口。如果服务端要求凭据或 TLS，请按实际要求配置。

   名称用于在 MQTTX 中区分连接，客户端 ID 用于服务端识别客户端。

   ![MQTTX Desktop 本地测试订阅者的连接设置](./assets/mqttx-desktop-connection-settings.png)

3. 连接订阅者并确认连接成功。
4. 点击**新建订阅**，输入主题 `test/mqtt`，选择 QoS 1 并确认。等待订阅成功后再发布消息。

### 发布消息并验证

1. 使用相同的服务端设置，新建并连接名为 `Test Publisher` 的客户端，客户端 ID 为 `desktop-publisher`。
2. 选中发布者，在发送区将主题改为 `test/mqtt`，正文改为 `{"message":"hello-002"}`。选择 QoS 1，保持 Retain 关闭，然后发送。

   切换连接时，发送区可能仍显示之前的主题或正文。请在发送前核对这两项。

3. 选中订阅者的**接收**（Received）选项卡，确认显示主题 `test/mqtt` 和正文 `{"message":"hello-002"}`。
4. 完成后断开两个客户端。

   ![断开连接后，MQTTX Desktop 订阅者仍显示测试消息](./assets/mqttx-desktop-received-message.png)

有关 MQTTX Desktop 的更多操作，请参见[消息的发布订阅](https://mqttx.app/zh/docs/get-started#%E6%B6%88%E6%81%AF%E7%9A%84%E5%8F%91%E5%B8%83%E8%AE%A2%E9%98%85)。

有关其他连接参数，请参见 [MQTT 连接设置](../mqtt/basics.md#mqtt-连接设置)。

## 使用 MQTTX Web 测试

在本机安装 [MQTTX CLI](https://mqttx.app/zh/docs/cli/downloading-and-installation)，用于发布消息。MQTTX Web 负责订阅。

[MQTTX Web 客户端](https://mqttx.app/web)通过 WebSocket 连接。快速开始中的本地节点使用以下端口：

- `1883` 用于 CLI 和 Desktop 示例中的 MQTT over TCP 连接。
- `8083` 用于浏览器客户端的未加密 MQTT over WebSocket 连接，路径为 `/mqtt`。
- `18083` 用于访问 EMQX Dashboard。

快速开始中的 Docker 命令只映射了 `1883` 和 `18083`。要使用 MQTTX Web，请将容器的 `8083` 也映射到主机端口，或使用已可访问的安全 WebSocket 监听器。详见 [Docker 部署](../../get-started/deploy/install-docker.md)和[监听器配置](../../guides/configuration/listener.md)。

如果网页通过 HTTPS 加载，浏览器可能阻止未加密的 `ws://` 连接。请使用配置了浏览器信任证书的 `wss://` 监听器，或在本地运行兼容的浏览器客户端。为 TCP 启用 TLS 后，仍需单独配置安全 WebSocket 监听器。

1. 打开 MQTTX Web，将客户端 ID 设为 `web-subscriber`，填写服务端地址、WebSocket 传输方式、监听器端口和路径。如果使用在本地运行的客户端连接未加密的本地监听器，填写主机 `127.0.0.1`、端口 `8083` 和路径 `/mqtt`。如果映射到了其他主机端口，请使用该端口。
2. 连接并确认成功。以 QoS 1 订阅 `test/mqtt`，等待订阅成功。
3. 保持浏览器客户端连接。在本机的另一个终端，通过 TCP 监听器向同一个服务端发布：

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i web-publisher \
     -t test/mqtt -q 1 -m '{"message":"hello-web-001"}'
   ```

   如果使用其他部署，请替换主机和 TCP 端口，并提供所需的凭据和 TLS 选项。发布命令的端口应为 TCP 端口。

4. 在 MQTTX Web 中确认收到主题 `test/mqtt`、正文 `{"message":"hello-web-001"}`。以实际收到的消息验证投递。
5. 完成后断开浏览器客户端。

MQTTX Web 界面示例（截图中的测试值与上述步骤不同）。

![MQTTX Web 界面示例（截图中的测试值与上述步骤不同）。](./assets/mqttx-web.png)

## 使用 Dashboard WebSocket 客户端测试

使用快速开始中的节点测试前，请按[使用 MQTTX Web 测试](#使用-mqttx-web-测试)中的说明，将 WebSocket 端口 `8083` 映射到主机端口。快速开始中的 Docker 命令只映射了 `1883` 和 `18083`。

连接由浏览器发起。如果 EMQX 运行在远程服务器上，工具中的 `localhost` 仍指运行浏览器的计算机。请确认浏览器能访问配置的监听器。打开 Dashboard 只说明管理端口可访问。

1. 打开 EMQX Dashboard 的 [WebSocket 客户端](../../guides/dashboard/diagnose.md#websocket-客户端)，输入服务端的 WebSocket 连接信息并连接。
2. 订阅 `test/mqtt` 并等待订阅成功。
3. 从连接到同一个服务端的另一个客户端向 `test/mqtt` 发布正文 `hello-003`。确保两个客户端使用不同的客户端 ID。
4. 在 Dashboard WebSocket 客户端中确认收到主题 `test/mqtt`、正文 `hello-003`。
5. 完成后断开 Dashboard WebSocket 客户端和另一个测试客户端。

Dashboard WebSocket 客户端界面示例。

![Dashboard WebSocket 客户端界面示例。](./assets/websocket-client.png)

## 未收到消息时如何排查

| 现象 | 排查方法 |
| --- | --- |
| 连接失败 | 检查主机、监听器状态、端口、传输方式、TLS 证书信任、凭据和 MQTT 版本。 |
| 一个客户端连接时，另一个客户端断开 | 检查客户端 ID 是否重复，并为每个客户端分配不同的 ID。 |
| 连接成功但订阅失败 | 检查订阅权限和 SUBACK 原因码。 |
| 订阅成功但发布失败 | 检查发布权限、主题是否合法、报文大小和 PUBACK 原因码。 |
| 订阅和发布均成功，但没有收到消息 | 确保先订阅再发布，核对主题的拼写和大小写，检查是否过期或被过滤。 |
| 只有浏览器客户端连接失败 | 检查 WebSocket 端口和路径、`ws` 或 `wss` 协议、证书信任、浏览器策略和网络可达性。 |

[EMQX 公共 MQTT 服务器](https://www.emqx.com/zh/mqtt/public-mqtt5-broker)仅适用于临时的非敏感示例。请在自己的服务端上验证认证、授权、保留行为和运维配置。

## 下一步

如需验证客户端身份并控制客户端可发布或订阅的主题，请参见[客户端认证](../authentication/index.md)和[客户端授权](../authorization/index.md)。

有关证书信任和加密连接，请参见 [MQTT over TLS](../tls/index.md)。

你也可以继续了解 [MQTT 消息功能](../../get-started/messaging/introduction.md)，或阅读 [MQTT 核心概念](../../get-started/messaging/mqtt-concepts.md)以理解测试结果。
