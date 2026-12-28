---
description: "通过 MQTT Source 接收远端服务端的消息，并验证本地重新发布，避免两个方向的规则产生消息循环。"
---

# 从另一个 MQTT 服务端接收消息

在第二个 MQTT 服务端订阅 `f/#`，将收到的消息重新发布到本地，主题加上 `sub/` 前缀。通过连接本地 EMQX 的客户端验证投递。

**验证环境**：在 macOS ARM64 主机的 Docker 中运行两个 EMQX 企业版 6.3.1 节点，使用 MQTTX CLI 1.13.0。原示例通过 Dashboard 创建连接器、Source 和规则，并在本地订阅者处验证了两条通过 QoS 1 从远端发来的不同消息。

可以接着[将 MQTT 消息发送到另一个服务端](data-bridge-mqtt.md)继续，也可按下文从头准备。

## 前提条件

- 启动 Docker 并安装 [MQTTX CLI](https://mqttx.app/zh/docs/cli/downloading-and-installation)。
- 如果共享 Docker 网络 `emqx-integration-network` 已存在，且 EMQX 容器 `emqx-integration` 正在该网络中运行，可以直接复用该测试环境。否则，请先按 HTTP 教程中的[共享测试环境准备步骤](data-bridge-webhook.md#前提条件)完成环境搭建，再返回本页。无需启动 HTTP 接收服务或创建 HTTP 集成。
- 如果 `docs-di-remote` 尚未运行，请先[启动第二个服务端](data-bridge-mqtt.md#前提条件)，无需创建发送规则或 Sink。
- 使用有权管理连接器和规则的账户打开本地 [Dashboard](http://127.0.0.1:18083)。本地练习环境允许匿名连接。如果使用自己的部署，请确保本地订阅者有权订阅 `sub/f/1`。

MQTT 客户端通过 `127.0.0.1:1883` 访问本地服务端，通过 `127.0.0.1:1884` 访问第二个服务端。连接器在 Docker 网络内使用 `mqtt-remote:1883`。如果连接实际远端服务，请使用可访问的 TCP/TLS 监听器，并提供有权订阅 `f/#` 的凭据。此连接器不使用 WebSocket 或 QUIC。

发送练习将本地 `t/#` 转发到远端 `pub/t/#`，接收练习将远端 `f/#` 重新发布到本地 `sub/f/#`。同时运行两个方向时，请保持这些主题范围独立。

## 创建共享连接器

复用发送练习中的 `my-mqtt-bridge`。如果尚未创建，请按[创建共享连接器](data-bridge-mqtt.md#创建共享连接器)中的步骤操作，然后返回。此练习使用 `mqtt-remote:1883` 和 MQTT `5.0`，将**连接池大小**设为 `1` 并关闭 TLS。添加 Source 前，确认连接器已连接。

## 创建 Source 和规则

1. 进入**数据集成** -> **规则** -> **创建**，将**规则 ID** 设为 `remote-to-mqtt`。
2. 在**数据输入**中选择默认的**消息**卡片，点击**删除**并确认。从尚未保存的规则中移除该 MQTT 输入。
3. 点击**添加输入**。将**输入类型**设为 **MQTT 服务**，保留 **Source** 为**创建 Source**。
4. 将**名称**设为 `mqtt-in`，**连接器**设为 `my-mqtt-bridge`。
5. 将**主题**设为 `f/#`，**QoS** 设为 `1`。保持 **No Local** 关闭、**Retain As Published** 开启。两条练习规则通过独立的输入和输出主题避免消息回流。
6. 点击**创建**。表单关闭后，Source 会出现在**数据输入**中。检查生成的 SQL 是否使用了实际的 Source 名称：

```sql
SELECT * FROM "$sources/mqtt:mqtt-in"
```

集群或多连接部署中，如果远端服务支持共享订阅，可使用 `$share/emqx-docs/f/#`。使用普通订阅时，每个匹配的订阅都可能收到一份消息。调整单连接配置前，先检查远端服务的共享订阅及授权方式。

在**动作输出**中点击**添加动作**，将**动作类型**设为**重新发布**并填写：

| 字段 | 值 |
| --- | --- |
| **主题** | `sub/${topic}` |
| **QoS** | `${qos}` |
| **Retain** | `false` |
| **消息内容** | `${payload}` |
| **直接投递** | 保持默认值 `false`。 |

点击**添加**，确认重新发布出现在**动作输出**中，再保存规则。重新发布动作执行后，Source 数据才会投递给本地 MQTT 订阅者。Source 的 Retain 字段为 `${retain}`，本地 MQTT 消息输入使用的是 `${flags.retain}`。本例显式设置 `false`，避免生成保留消息。

## 验证本地 MQTT 消息

先在本机的一个终端订阅**本地** EMQX 的主题，并保持客户端运行：

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i local-check-sub -t 'sub/f/1' -q 1
```

等待订阅成功且 Source 已连接。在另一个终端连接**第二个服务端**的 `1884` 端口并发布：

```bash
mqttx pub -h 127.0.0.1 -p 1884 -V 5.0 -i remote-check-pub -t 'f/1' -q 1 -m '{"test_id":"mqtt-in-001","temperature":25.6}'
```

确认本地订阅者在 `sub/f/1` 收到 `mqtt-in-001` 和 `25.6`。再发送第二条消息：

```bash
mqttx pub -h 127.0.0.1 -p 1884 -V 5.0 -i remote-check-pub -t 'f/1' -q 1 -m '{"test_id":"mqtt-in-002","temperature":25.6}'
```

确认同一主题上收到 `mqtt-in-002`。重复测试时请换用新的测试 ID。请以本地订阅者收到的消息验证投递。

如果没有收到消息，检查发布者端口为 `1884`、订阅者端口为 `1883`，以及规则是否启用、重新发布的消息正文是否使用 `${payload}`。如果收到重复副本，请检查连接池大小和各节点的订阅。如果消息反复转发，请停用受影响的规则并比较两个方向的输入和输出主题。**No Local** 仅影响同一个 MQTT 5.0 连接发布的消息，跨服务端的循环需通过主题和规则设计避免。

## 清理

按 Ctrl+C 停止订阅者。在 Dashboard 中先删除 `remote-to-mqtt`，再删除 `mqtt-in`。

如果也做过发送练习且尚未清理，请先删除 `mqtt-to-remote`，再删除 `mqtt-send`。两个方向都不再使用 `my-mqtt-bridge` 后才删除它。若远端服务保留会话，请按 Clean Start 和会话设置检查远端的订阅和会话过期。

两个方向均已完成后，可移除第二个服务端。这些命令会删除其练习数据：

```bash
docker stop docs-di-remote
docker rm -v docs-di-remote
```

如果还要进行其他集成练习，请保留 `emqx-integration` 和 `emqx-integration-network`。否则，在移除所有目标容器后[清理共享测试环境](data-bridge-webhook.md#清理)。

接下来可以[选择其他集成](data-bridges.md)、[向远端发送 MQTT 消息](data-bridge-mqtt.md)，或查看 [Source 字段和 Retain 行为](data-bridge-mqtt-reference.md#source-字段和订阅选项)与[投递行为](delivery.md)。
