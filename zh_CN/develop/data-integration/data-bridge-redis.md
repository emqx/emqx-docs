---
description: "使用 EMQX Sink 将各 MQTT 客户端的最新消息缓存到 Redis，并验证连续更新。"
---

# 将 MQTT 消息缓存到 Redis

将每个客户端最近发布的 MQTT 消息缓存到 Redis。使用同一客户端发布两条不同的消息，确认后一条会替换前一条。

**验证环境**：macOS ARM64 主机上的 Docker、EMQX 企业版 6.3.1、Redis 7.4.2 和 MQTTX CLI 1.13.0。原示例在 Dashboard 中创建连接器、Sink 和规则，并先后读取同一个 Redis 键，确认第二条消息的正文和时间戳替换了第一条。

## 前提条件

准备可运行 Linux 容器的 Docker、[MQTTX CLI](https://mqttx.app/zh/docs/cli/downloading-and-installation) 和 EMQX Dashboard 访问权限。本例使用 EMQX 企业版 6.3.1 和 Redis 7.4.2。Redis 在临时 Docker 网络中运行，无需认证，也不向主机映射端口。连接已有部署时，请使用每个 EMQX 节点均可访问的地址，并按要求配置凭据和 TLS。

如果共享 Docker 网络 `emqx-integration-network` 已存在，且 EMQX 容器 `emqx-integration` 正在该网络中运行，可以直接复用该测试环境，继续[准备目标库](#准备目标库)。也可以复用 [MySQL](data-bridge-mysql.md) 教程中的共享测试环境。否则，请先按 HTTP 教程中的[共享测试环境准备步骤](data-bridge-webhook.md#前提条件)完成环境搭建，再返回本页。无需启动 HTTP 接收服务或创建 HTTP 集成。

本例使用 [Dashboard](http://127.0.0.1:18083)。这个独立的 EMQX 实例允许匿名 MQTT 连接，且不会继承快速开始中的认证和授权设置。请将它限制在本地环境。如果要让其他计算机访问 EMQX，请先查看[安全指南](../../guides/security-guide.md)。

<a id="1-prepare-the-destination"></a>

## 准备目标库

在本机执行：

```bash
docker run -d --name docs-di-redis --network emqx-integration-network --network-alias redis redis:7.4.2
docker exec docs-di-redis redis-cli PING
```

等待返回 `PONG`。首次写入时，`HSET` 会创建哈希结构，无需事先创建表。本例使用**单节点**模式和数据库 `0`。

如果 Redis 要求认证，请确保连接器有权执行 `HSET`，用于验证的客户端有权执行 `HGETALL`。对于通过 `requirepass` 启用密码认证的 Redis，请使用已配置的用户或默认用户。只有在创建了 `admin` ACL 用户的情况下，才使用该用户名。

<a id="2-create-the-connector"></a>

## 创建连接器

1. 在 Dashboard 中进入**数据集成** -> **连接器**。列表为空时，直接选择 **Redis** 卡片。否则，点击**创建**，选择 **Redis** 后点击**下一步**。填写：

   | 字段 | 值 |
   | --- | --- |
   | **连接器名称** | `docs_redis` |
   | **Redis 模式** | **单节点**（Single） |
   | **服务器地址** | `redis:6379` |
   | **用户名和密码** | 在本次隔离练习中均留空。 |
   | **数据库** | `0` |
   | **启用 TLS** | 在本次隔离练习中关闭。 |

2. 点击**测试连接**，确认通过后点击**创建**。在**创建成功**对话框中，点击**返回连接器列表**，确认 `docs_redis` 已连接。

EMQX 容器中的 `127.0.0.1` 指该容器自身。本练习使用 Redis 的网络别名 `redis`。

<a id="3-create-the-rule-and-sink"></a>

## 创建规则和 Sink

1. 进入**数据集成** -> **规则** -> **创建**。将**规则 ID** 设为 `docs_redis_send`，输入：

   ```sql
   SELECT clientid, payload, timestamp
   FROM "docs/redis"
   ```

2. 点击**添加动作**。将**动作类型**设为 **Redis**，保留**动作**为**创建动作**。将**名称**设为 `docs_redis_sink`，选择连接器 `docs_redis`。将 **Redis 命令模板**设为：

   ```text
   HSET emqx_messages:${clientid} payload ${payload} timestamp ${timestamp}
   ```

   键包含客户端 ID。同一客户端每发送一条消息，就更新该键的 `payload` 和 `timestamp` 字段。

3. 点击**创建**。确认 `docs_redis_sink` 出现在**动作输出**中，再保存规则。请先验证写入，再调整备选动作和性能参数。

<a id="4-publish-and-verify"></a>

## 发布并验证

在本机执行：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-redis-pub -t docs/redis -m '{"event_id":"redis-001","temperature":21.5}'
docker exec docs-di-redis redis-cli -n 0 HGETALL emqx_messages:docs-redis-pub
```

确认 `payload` 包含 `redis-001` 和温度 `21.5`，`timestamp` 为最近的毫秒级 Unix 时间戳。默认使用异步查询模式，查询结果可能不会立即更新。必要时等待几秒再读。

确认首次写入后，**使用相同的客户端 ID** 发布第二条消息，再读取同一个键：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-redis-pub -t docs/redis -m '{"event_id":"redis-002","temperature":22.5}'
docker exec docs-di-redis redis-cli -n 0 HGETALL emqx_messages:docs-redis-pub
```

确认 `payload` 已变为包含 `redis-002` 和 `22.5` 的值，且时间戳已更新。此模板只缓存最新消息，之前的 `redis-001` 已被替换。

重新测试时请使用新的事件 ID，避免把旧值当成本次结果。写入失败时，可在 Dashboard 中检查 `docs_redis_send` 及其 Sink 的指标。是否更新成功以 Redis 中的值为准。

## 未写入数据时如何排查

| 现象 | 排查方法 |
| --- | --- |
| 连接器断开 | 检查 Redis 是否就绪、`redis:6379` 是否可达，以及共享 Docker 网络、模式、凭据和 TLS 设置。 |
| 规则未匹配 | 确认主题为 `docs/redis`、规则已启用，且消息发布到了实际运行规则的实例。 |
| 规则匹配但写入失败 | 查看 Sink 错误，检查规则字段、命令参数和账号权限。如果该键是其他数据类型，Redis 会返回 `WRONGTYPE`，请为此练习使用专用哈希键。 |
| 读不到键，或仍只能看到第一条消息 | 确认从当前实例的数据库 `0` 读取键 `emqx_messages:docs-redis-pub`。使用相同的发布客户端 ID，并为异步投递和批量请求留出时间。 |

## 清理

在 Dashboard 中依次删除规则 `docs_redis_send`、Sink `docs_redis_sink` 和连接器 `docs_redis`。移除连接器前，请确认没有其他集成使用它。

如果保留 Redis 容器，停止规则后仅移除本练习的键：

```bash
docker exec docs-di-redis redis-cli -n 0 DEL emqx_messages:docs-redis-pub
```

如果不再需要此临时 Redis 容器，可以移除容器及其数据：

```bash
docker stop docs-di-redis
docker rm -v docs-di-redis
```

如果还要继续 [MQTT 转发](data-bridge-mqtt.md)或其他练习，请保留 `emqx-integration` 和 `emqx-integration-network`。所有练习完成后，按[共享测试环境清理步骤](data-bridge-webhook.md#清理)操作，跳过未创建的 HTTP 专用资源。

## 配置选项与行为

同一客户端的消息会更新同一个哈希键。若需要保存历史，请采用其他数据模型。此模板未设置过期时间。应用需要过期策略时，请单独配置。

如需按主题统计丢弃的消息，请创建独立规则，使用 `SELECT topic FROM "$events/message/dropped"`。新建 Sink 并复用 Redis 连接器，将 **Redis 命令模板**设为 `HINCRBY emqx_message_dropped_count ${topic} 1`。每当匹配的事件写入 Redis，相应主题的计数就加 1。使用 `HGET emqx_message_dropped_count <topic>` 查询计数。

有关确认范围、重试、重复、缓冲和备选动作，请参见[投递与失败处理](delivery.md)。应单独验证故障和重启时的投递结果。

## 下一步

- [将消息发送到另一个 MQTT 服务端](data-bridge-mqtt.md)，再[从远端接收消息](data-bridge-mqtt-receive.md)。
- [将消息写入 MySQL 保存历史](data-bridge-mysql.md)。
- [转换或筛选规则输出](rule-get-started.md)。
- [选择其他集成](data-bridges.md)。
