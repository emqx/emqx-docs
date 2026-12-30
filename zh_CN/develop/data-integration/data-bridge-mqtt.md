---
description: "使用 EMQX 连接器和 Sink 将 MQTT 消息转发到另一个 MQTT 服务端，并在远端订阅者处验证投递。"
---

# 将 MQTT 消息发送到另一个 MQTT 服务端

将本地 `t/#` 匹配的消息转发到第二个 MQTT 服务端，并为主题加上 `pub/` 前缀。通过连接到第二个服务端的订阅客户端验证投递。

**验证环境**：在 macOS ARM64 主机的 Docker 中运行两个 EMQX 企业版 6.3.1 节点，使用 MQTTX CLI 1.13.0。原示例通过 Dashboard 创建连接器、Sink 和规则，并通过 QoS 1 在远端订阅者处验证了两条不同的消息。

可以在[将消息缓存到 Redis](data-bridge-redis.md)后继续此练习，也可以直接按以下步骤搭建环境。

## 前提条件

- 启动 Docker 并安装 [MQTTX CLI](https://mqttx.app/zh/docs/cli/downloading-and-installation)。
- 如果共享 Docker 网络 `emqx-integration-network` 已存在，且 EMQX 容器 `emqx-integration` 正在该网络中运行，可以直接复用该测试环境。否则，请先按 HTTP 教程中的[共享测试环境准备步骤](data-bridge-webhook.md#前提条件)完成环境搭建，再返回本页。无需启动 HTTP 接收服务或创建 HTTP 集成。
- 使用有权创建连接器和规则的账户打开本地 [Dashboard](http://127.0.0.1:18083)。

在共享 Docker 网络上启动第二个服务端。在本机执行：

```bash
docker run -d --name docs-di-remote --network emqx-integration-network --network-alias mqtt-remote --hostname docs-remote.emqx.local -e EMQX_NODE_NAME=emqx@docs-remote.emqx.local -e EMQX_SECURITY_PROFILE=legacy -p 127.0.0.1:1884:1883 emqx/emqx-enterprise:6.3.1
docker exec docs-di-remote emqx ctl status
```

等待状态显示 **is started**。如果接收练习已经创建了 `docs-di-remote`，请直接复用。

| 连接 | 地址 |
| --- | --- |
| MQTT 客户端到本地 EMQX | `127.0.0.1:1883` |
| MQTT 客户端到第二个服务端 | `127.0.0.1:1884` |
| 本地 EMQX 连接器到第二个服务端 | `mqtt-remote:1883` |

两个服务端均接受匿名 MQTT 连接，只用于临时测试。第二个服务端未对外映射 Dashboard 端口。如果使用自己的远端服务，请使用可访问的 TCP/TLS 监听器，并提供具有测试主题权限的凭据。此连接器不使用 WebSocket 或 QUIC。

同时练习两个方向时，保持主题范围独立。发送流程将本地 `t/#` 转发到远端 `pub/t/#`，接收流程将远端 `f/#` 重新发布到本地 `sub/f/#`。这两条规则的输出均不会匹配另一条规则的输入，因此不会形成消息循环。

## 创建共享连接器

如果接收练习已创建指向第二个服务端的 `my-mqtt-bridge`，可直接复用并[创建发送规则](#创建发送规则)。

1. 打开**数据集成** -> **连接器** -> **创建**，选择 **MQTT 服务**并点击**下一步**。连接器列表为空时可直接点击 **MQTT 服务**卡片。填写以下配置。

   | 字段 | 值 |
   | --- | --- |
   | **连接器名称** | `my-mqtt-bridge` |
   | **服务器地址** | `mqtt-remote:1883` |
   | **MQTT 版本** | `v5 (5.0)` |
   | **用户名和密码** | 本练习中留空。 |
   | **启用 TLS** | 本练习中关闭。 |
   | **Clean Start** | 保持默认的开启状态。 |
   | **高级设置** -> **连接池大小** | 将默认值 `8` 改为 `1`。 |

   客户端 ID 前缀和静态客户端 ID 留空。连接远端 TLS 监听器时，请显式启用 TLS 并配置证书。仅设置地址前缀不会启用 TLS。

2. 点击**测试连接**，确认通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认连接器已连接。如果远端要求固定的客户端 ID，请[按节点配置静态客户端 ID](data-bridge-mqtt-reference.md#配置静态客户端-id)。发送 Sink 和接收 Source 可复用该连接器。

## 创建发送规则

1. 进入**数据集成** -> **规则** -> **创建**，将**规则 ID** 设为 `mqtt-to-remote`，输入：

   ```sql
   SELECT * FROM "t/#"
   ```

2. 点击**添加动作**。将**动作类型**设为 **MQTT 服务**，保留**动作**为**创建动作**，填写：

   | 字段 | 值 |
   | --- | --- |
   | **名称** | `mqtt-send` |
   | **连接器** | `my-mqtt-bridge` |
   | **主题** | `pub/${topic}` |
   | **QoS** | `1` |
   | **Retain** | `false` |
   | **消息内容** | `${payload}` |

3. 点击**创建**，确认 `mqtt-send` 出现在**动作输出**中，再保存规则。此配置将 `t/1` 映射为 `pub/t/1`。如果希望保留输入 QoS 或 Retain 标志，请在远端支持的前提下分别使用 `${qos}` 和 `${flags.retain}`。

## 在远端验证投递

先在本机的一个终端中连接**第二个服务端**，启动订阅者并保持运行：

```bash
mqttx sub -h 127.0.0.1 -p 1884 -V 5.0 -i remote-check-sub -t 'pub/t/1' -q 1
```

确认订阅成功后，在另一个终端向**本地** EMQX 发布：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"mqtt-out-001","temperature":25.6}'
```

确认订阅者在 `pub/t/1` 上收到 `mqtt-out-001` 和 `25.6`。再发布一条消息：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"mqtt-out-002","temperature":25.6}'
```

确认 `mqtt-out-002` 也到达同一主题。重复测试时请更换测试 ID。连接器状态和规则计数可辅助排查，以远端订阅者收到的匹配正文确认投递。

如果未收到消息，请确认规则已启用、SQL 匹配 `t/1`、Sink 使用 `${payload}`，且订阅者连接的是远端端口 `1884`。连接其他远端服务时，还应检查发布和订阅权限与 TLS 设置。

## 清理

按 Ctrl+C 停止订阅者。如果还要[接收远端 MQTT 消息](data-bridge-mqtt-receive.md)，请保留两个服务端和 `my-mqtt-bridge`。发送规则也可保持启用，其主题过滤器不会匹配接收练习中的本地输出。

完成发送练习后，先删除 `mqtt-to-remote`，再删除 `mqtt-send`。仅在没有其他动作或 Source 使用时，才删除 `my-mqtt-bridge`。本例将 Retain 设为 `false`。

当两个练习都不再需要第二个服务端时，可执行以下命令移除它。这会删除该容器中的练习数据：

```bash
docker stop docs-di-remote
docker rm -v docs-di-remote
```

如需继续其他集成练习，可保留 `emqx-integration` 和 `emqx-integration-network`。所有目标容器移除后，再[清理共享测试环境](data-bridge-webhook.md#清理)。

接下来可以[接收远端 MQTT 消息](data-bridge-mqtt-receive.md)、[选择其他集成](data-bridges.md)，或查看 [MQTT 集成参考](data-bridge-mqtt-reference.md)。
