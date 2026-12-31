# 保留消息

发布消息时设置 RETAIN 标志，可以为主题保存最新值。即使发布者已断开连接，新订阅匹配该主题时也能立即获取这个值。EMQX 为每个主题最多保存一条保留消息。新值会覆盖旧值，因此订阅者无法通过保留消息回放历史记录。

<a id="使用-mqttx-cli-发布保留消息"></a>

## 使用 MQTTX CLI 保存和替换保留消息

以下 [MQTTX](../../develop/clients/test-clients.md) 命令连接本机的 EMQX（`127.0.0.1:1883`）。如使用其他部署环境，请调整地址、认证凭据和 TLS 设置。请确认客户端具备相应的测试主题发布或订阅权限。

选择没有其他发布者的测试主题。请确认 EMQX 允许发布保留消息（`mqtt.retain_available = true`），且已启用保留消息存储功能（`retainer.enable = true`）。先发布两条消息，再订阅，以区分保留消息回放和实时投递。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -t factory/device1/state -q 1 --retain -m state-001
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -t factory/device1/state -q 1 --retain -m state-002
```

启动新的订阅者。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i retained-reader -t 'factory/+/state' -q 1 -v
```

对于主题 `factory/device1/state`，应只收到带 RETAIN 标志的 `state-002`。后续未设置 RETAIN 标志的消息可以投递给在线订阅者，但不会替换或删除已保存的值。

## 清除已保存的值

在另一个终端中发布一条有效载荷为零字节且设置了 RETAIN 标志的消息。使用空字符串，不要输入空格。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -t factory/device1/state -q 1 --retain -m ''
```

在线订阅者可能收到这条空消息。按 Ctrl+C 停止订阅者，重新运行订阅命令，确认 EMQX 不再回放 `state-002`。删除保留消息无法撤回已投递的副本。

<a id="使用-mqttx-desktop-发布保留消息"></a>

## 使用 MQTTX Desktop 对比实时消息和保留消息

1. 连接名为 `Demo` 的发布者。选择尚无保留消息的测试主题。

   ![发布者连接设置](./assets/retain-message-new-connection.png)

2. 不勾选 **Retain**，向 `sensor/t1` 发送一条消息。

   ![未设置 RETAIN 标志的消息](./assets/retain-message-send.png)

3. 勾选 **Retain**，依次向 `sensor/t2` 发送 `1` 和 `2`。发送两条消息时均需勾选 **Retain**。

   ![向同一主题发布两条保留消息](./assets/retain-message-send-2.png)

4. 使用不同的客户端 ID 连接 `Subscriber`。点击**添加订阅**，在 **Topic** 中输入 `sensor/+`，点击**确定**。过滤器匹配两个主题，但只有 `sensor/t2` 有保留值。确认订阅者收到 `2`。

   ![订阅者收到最新的保留值](./assets/retain-message-receive.png)

## 控制回放和过期时间

| MQTT 5.0 选项 | 作用 |
| --- | --- |
| Retain Handling = `0`（默认） | 订阅时发送匹配的保留消息。 |
| Retain Handling = `1` | 仅在订阅原先不存在时发送匹配的保留消息。 |
| Retain Handling = `2` | 订阅时不发送保留消息。 |
| Retain As Published | 实时投递时，设为 `1` 保留发布时的 RETAIN 标志，设为 `0`（默认值）则清除此标志。该选项不影响消息存储。 |
| Message Expiry Interval | 限制消息生存时间，单位为秒。在 MQTTX CLI 中使用 `--message-expiry-interval`。 |

EMQX 默认不限制保留时间（`0s`），并使用内存存储（`ram`）。发布者仍可为消息设置过期时间。如需在整个集群重启后保留消息，请配置并验证磁盘存储。有关存储方式、过期时间、容量和速率限制，请参见[设置保留消息](../../guides/dashboard/retained.md#设置保留消息)。

从 EMQX 6.3.4 开始，订阅精确主题时，EMQX 不经过通配符订阅的派发队列，也不受该队列的派发速率限制。派发队列已满时，通配符订阅者本次可能只收到部分保留消息，甚至一条也收不到。请检查日志中是否有 `retained_read_dropped` 告警。

保留值属于主题，离线队列属于[会话](../../develop/mqtt/basics.md#会话保留与恢复)。新会话可通过普通订阅获得保留值。[共享订阅](../../develop/mqtt/shared-subscriptions.md)不会回放保留消息。

<a id="在-dashboard-中查看保留消息"></a>

## 在 Dashboard 中检查保留消息

<a id="保留消息列表"></a>

### 查找消息

进入**监控** → **保留消息**。按主题或通配符过滤器搜索，查看主题、QoS、发布时间和发布者的客户端 ID。点击**查看 Payload** 检查消息内容，点击**刷新**更新列表，或点击**设置**配置保留消息。

![Dashboard 中的保留消息列表](./assets/retained-messages-dashboard.png)

默认情况下，列表还可能包含 `$SYS/brokers/+/sysdescr`（节点描述）、`$SYS/brokers/+/version`（节点版本）和 `$SYS/brokers`（集群节点列表）。其中 `+` 匹配节点名称。

<a id="删除保留消息"></a>

### 删除测试消息

在测试主题 `sensor/t2` 所在行点击**删除**。**清除全部**会删除整个集群中的保留消息。

如果实时投递正常但无法回放，请检查 RETAIN 标志、Retain Handling、保留消息功能是否启用、过期时间和存储限制。仅凭发布确认无法判断消息是否已保存。
