---
title: 管理 Agent
---

<span id="管理-agent"></span>

# 注册和管理 A2A Agent

注册 Agent Card 后，您可以通过另一个 MQTT 客户端发现该卡片，并验证 EMQX 报告的连接状态。示例使用 EMQX Enterprise 6.3.4，验证范围为 Agent 发现和管理，不涉及实际任务执行。

## 前提条件

EMQX 从 6.2.0 开始提供 A2A Registry。

- 准备具有管理员权限的私有 EMQX 部署和 MQTT 5 客户端。示例使用本机的 `127.0.0.1:1883`。连接远程部署时，请替换地址并配置相应的 TLS 和认证参数。
- 启用[保留消息](../../../get-started/messaging/mqtt-retained-message.md)。A2A Registry 通过保留消息存储和查询 Agent Card。
- 允许 Agent 向自己的发现主题发布消息，并授予观察客户端相应的订阅权限。将 Agent 的 MQTT 客户端 ID 绑定到认证身份。
- 检查[挂载点和命名空间设置](./architecture.md#挂载点与命名空间)。如果挂载后的主题无法被 Registry 识别，即使消息发布成功，Agent 也可能未注册。
- 避免两个客户端同时使用相同的客户端 ID，以免新连接接管已有连接。

<span id="通过-dashboard"></span>

## 启用 A2A Registry

在 EMQX Dashboard 中进入 **A2A 注册** -> **设置**，打开**启用 A2A Registry** 开关，保持**验证 Schema** 开启并保存修改。

<span id="通过配置文件"></span>

在配置文件中启用时，请根据[配置来源](../../../guides/configuration/configuration.md)的优先级和重启要求添加以下配置。

```hocon
a2a_registry {
  enable = true
  validate_schema = true
}
```

| 配置项 | 6.3.4 默认值 | 说明 |
| --- | --- | --- |
| `enable` | `false` | 启用注册表的消息处理和管理功能。 |
| `validate_schema` | `true` | 根据内置的 Agent Card JSON Schema 校验卡片。关闭后，卡片仍须是 JSON 对象。 |

EMQX 6.3.4 的 A2A Registry 仅支持以上两个配置项。请分别配置传输参数、消息大小限制和访问控制。注册表不支持设置注册速率限制或获取 JWKS 的参数。

## 准备 Agent Card

在运行发布客户端的计算机上，将以下内容保存为 `agent-card.json`。示例使用本地测试端点，实际部署时请将接口地址替换为 Agent 使用的传输端点。

```json
{
  "name": "IoT Operations Agent",
  "description": "Inspects factory alerts.",
  "supportedInterfaces": [
    {
      "url": "mqtt://127.0.0.1:1883",
      "protocolBinding": "MQTT",
      "protocolVersion": "1.0"
    }
  ],
  "version": "1.0.0",
  "capabilities": {"streaming": true},
  "defaultInputModes": ["text/plain"],
  "defaultOutputModes": ["text/plain"],
  "skills": [
    {
      "id": "inspect",
      "name": "Inspect alert",
      "description": "Inspects a factory alert.",
      "tags": ["diagnostics"]
    }
  ]
}
```

Agent Card 用于描述 Agent。注册卡片不会创建或启动 Agent。添加能力或安全元数据时，请参见 [Agent Card 字段](./architecture.md#agent-card-字段)。

以下三种注册方式任选其一。截图用于说明操作位置，标识和完整 JSON 请以本文示例为准。

<span id="注册-agent"></span>

<span id="通过-mqttx"></span>

## 通过 MQTT 注册

使用 [MQTTX Desktop](https://mqttx.app/downloads) 检查在线状态时，请保持 Agent 连接。

1. 创建一个 MQTT 5 连接作为观察客户端，使用独立的客户端 ID，例如 `a2a-observer-001`。
2. 使用观察客户端以 QoS 1 订阅 `$a2a/v1/discovery/com.example/factory-a/+`。
3. 创建 Agent 连接，选择 MQTT 5，客户端 ID 设为 `com.example/factory-a/iot-ops-agent-001`。

   <img src="./assets/register_agent_mqttx_connection.png" alt="MQTTX 连接设置" width="1442" height="924" style="max-width: 100%; height: auto;" />

4. 将 `agent-card.json` 的完整内容发布到 `$a2a/v1/discovery/com.example/factory-a/iot-ops-agent-001`。将 **QoS** 设为 `1`，开启 **Retain**。

   <img src="./assets/register_agent_mqttx_send.png" alt="MQTTX 发布设置" width="1452" height="1296" style="max-width: 100%; height: auto;" />

5. 确认观察客户端收到相同的卡片，且 **A2A 注册**页面列出该 Agent。连接保持在线时，收到的发现消息包含 `a2a-status=online` 和 `a2a-status-source=emqx`。

每段标识只能使用英文字母、数字、英文句点、下划线或连字符。EMQX 会检查发布者的客户端 ID 是否与发现主题中的组织、单元和 Agent 标识一致。

### 使用 MQTTX CLI 单次注册

在可访问 Broker 的计算机上运行 [MQTTX CLI](https://mqttx.app/cli)。如果 MQTTX Desktop 中已有相同客户端 ID 的连接，请先断开。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5 \
  -i 'com.example/factory-a/iot-ops-agent-001' \
  -t '$a2a/v1/discovery/com.example/factory-a/iot-ops-agent-001' \
  -m "$(cat agent-card.json)" -q 1 -r
```

命令执行后，发布客户端可能断开连接。卡片仍会保留，Agent 可能显示为**离线**。请查询注册表并核对卡片内容，确认是否注册成功。

::: warning 验证卡片的存储和投递结果
在 EMQX 6.3.4 中，如果卡片无效、发布者的客户端 ID 不匹配或未开启 Retain，Registry 可能会拦截消息，但发布者仍可能收到原因码不表示错误的 PUBACK。请同时检查注册表和订阅端。更新卡片时请比较完整内容，更新被拒绝后原卡片可能仍然存在。
:::

<span id="通过-dashboard-1"></span>

## 通过 Dashboard 注册

1. 在 Dashboard 中确认当前命名空间。如果未选择命名空间，Agent 将注册到全局命名空间。进入 **A2A 注册**，点击**注册 Agent**。
2. 将**组织 ID** 设为 `com.example`，**单元 ID** 设为 `factory-a`，**Agent ID** 设为 `iot-ops-agent-001`。
3. 在 **Agent Card JSON** 中粘贴完整卡片。点击**帮助**可查看必填字段和示例。
4. 点击**注册 Agent**。

通过管理接口注册只会存储卡片。在对应的 MQTT 客户端连接前，Agent 显示为离线。

<span id="通过-cli"></span>

## 通过节点 CLI 注册

从 EMQX 6.3.4 开始，如果未启用 A2A Registry，`emqx ctl a2a_registry` 命令会输出包含 `A2A Registry is not enabled` 的 JSON 错误信息，并以非零状态码退出。

将 `agent-card.json` 放在 EMQX 节点上，确保运行 EMQX 的用户有读取权限。在 EMQX 安装环境中运行以下命令。

```bash
emqx ctl a2a_registry register \
  com.example factory-a iot-ops-agent-001 /path/to/agent-card.json
```

三个标识通过命令行参数传入，文件只需包含上面的 Agent Card。如果使用 Docker，请将文件复制到容器内，在容器中执行命令并使用容器内的文件路径。

<span id="查看已注册的-agent"></span>

## 查看和发现 Agent

<span id="通过-dashboard-2"></span>

### 在 Dashboard 中查看卡片

在 **A2A 注册**页面，可按**组织 ID**、**单元 ID** 和 **Agent ID** 筛选 Agent。这三个字段仅支持精确匹配。列表中还会显示 Agent 的名称、版本、命名空间、描述和在线状态。

点击目标 Agent 所在行的**编辑**，即可在 **Agent Card JSON** 字段中查看或复制卡片内容。查看后点击**取消**返回列表。如需更新卡片，修改后点击**保存**。

<img src="./assets/view_agent_via_dashboard.png" alt="已注册的 Agent" width="1585" height="398" style="max-width: 100%; height: auto;" />

<span id="通过-cli-1"></span>

### 在 EMQX 节点上查询

```bash
emqx ctl a2a_registry list
emqx ctl a2a_registry list --org-id com.example --status online
emqx ctl a2a_registry get com.example factory-a iot-ops-agent-001
emqx ctl a2a_registry stats
```

`get` 返回卡片记录，找不到匹配记录时返回 `null`。`stats` 统计指定命名空间内的已注册卡片，包括离线 Agent 的卡片。

这些命令默认查询全局命名空间。要查询托管命名空间（如 `tenantA`），请指定 `--namespace`。

```bash
emqx ctl a2a_registry list --namespace tenantA --org-id com.example
emqx ctl a2a_registry get --namespace tenantA com.example factory-a iot-ops-agent-001
emqx ctl a2a_registry stats --namespace tenantA
```

### 通过 MQTT 发现 Agent

根据需要选择最小的订阅范围。

| 范围 | 主题过滤器 |
| --- | --- |
| 组织 | `$a2a/v1/discovery/com.example/+/+` |
| 单元 | `$a2a/v1/discovery/com.example/factory-a/+` |
| 单个 Agent | `$a2a/v1/discovery/com.example/factory-a/iot-ops-agent-001` |

在客户端计算机上运行以下命令。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5 \
  -i 'a2a-observer-cli-001' \
  -t '$a2a/v1/discovery/com.example/factory-a/+' -v
```

订阅后，客户端通常会收到匹配的保留卡片。从 EMQX 6.3.4 开始，如果保留消息派发队列已满，使用通配符订阅的客户端可能只收到部分卡片，甚至一张也收不到。请检查 EMQX 日志中是否有 `retained_read_dropped` 告警，或运行 `emqx ctl a2a_registry list` 查看已注册的 Agent。

`-v` 会同时打印主题和载荷。请使用能显示 MQTT 5 用户属性的客户端查看连接状态。有关限制，请参见 [Agent 在线状态](./architecture.md#agent-在线状态)。

<span id="通过-dashboard-3"></span>

<span id="通过-mqtt"></span>

<span id="通过-cli-2"></span>

## 删除 Agent

删除卡片只会移除发现信息，不会断开 Agent 的连接或阻止其重新注册。如果需要永久移除卡片，请先停止 Agent 的自动注册逻辑。

| 方式 | 操作 |
| --- | --- |
| Dashboard | 点击目标 Agent 所在行的**删除**。在确认框中核对命名空间、组织 ID、单元 ID、Agent ID 和卡片内容，然后点击**删除**。 |
| MQTT | 使用与 Agent 匹配的客户端 ID，向其发现主题发布空载荷消息，开启 Retain 并使用 QoS 1。 |
| 节点 CLI | 运行 `emqx ctl a2a_registry delete com.example factory-a iot-ops-agent-001`。删除指定命名空间中的卡片时，在三个标识前添加 `--namespace tenantA`。 |

使用以下命令删除卡片前，请先断开已使用该客户端 ID 的连接。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5 \
  -i 'com.example/factory-a/iot-ops-agent-001' \
  -t '$a2a/v1/discovery/com.example/factory-a/iot-ops-agent-001' \
  -m '' -q 1 -r
```

确认 CLI 的 `get` 命令返回 `null`，并重新订阅发现主题，确认没有收到该 Agent 的保留卡片。测试结束后，关闭测试客户端并删除本地卡片文件。

## 排查卡片缺失或未更新的问题

| 现象 | 排查方法 |
| --- | --- |
| 注册表提示保留消息功能已关闭。 | 启用保留消息后重试。 |
| 收到 PUBACK，但找不到新卡片。 | 检查注册表是否启用、卡片是否符合 Schema、Retain 是否开启、发布者的客户端 ID 是否匹配，以及主题和挂载点是否正确。在日志中查看校验警告。 |
| 更新后仍显示旧卡片。 | 比较完整载荷，检查更新是否被拒绝。 |
| 已注册的 Agent 显示为离线。 | 确认对应的客户端 ID 有活跃连接。通过 CLI 或 Dashboard 注册不会建立 MQTT 连接。 |
| 已有订阅者未收到状态变化通知。 | EMQX 在投递时附加连接状态。需要主动检测时，可重新发布卡片、配置遗嘱或通过请求和回复检查应用状态。 |
| 删除的卡片再次出现。 | 停止或重新配置自动发布卡片的 Agent 进程。 |

下一步，请参见[请求与回复及任务状态](./architecture.md#请求与回复及任务状态)。
