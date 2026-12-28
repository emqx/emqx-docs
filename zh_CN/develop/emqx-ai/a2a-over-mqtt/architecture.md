---
title: A2A over MQTT 工作原理
---

<span id="a2a-over-mqtt-工作原理"></span>

# 了解 A2A over MQTT 的通信过程

请求方发现响应方的 Agent Card 后，先订阅自己的回复主题，再通过 EMQX 发送任务。A2A Registry 管理用于发现 Agent 的元数据。双方负责执行任务、处理重试和维护会话状态。

本文介绍 EMQX 企业版 6.3.4 的注册表行为。请求和回复遵循基于 A2A 1.0.0 的 [A2A over MQTT 0.1 传输规范](https://www.emqx.com/mqtt-for-ai/a2a-over-mqtt/specification/0.1/basic/mqtt_transport.html)。

<span id="架构"></span>

## 参与方及其职责

| 参与方 | 职责 |
| --- | --- |
| 响应方 Agent | 发布 Agent Card，订阅请求主题，校验并执行请求，返回结果。 |
| 请求方 Agent | 发现合适的响应方，先订阅回复主题再发送请求，匹配回复并管理超时。同一个 Agent 可以兼任两种角色。 |
| EMQX | 对 MQTT 连接进行认证，检查主题访问权限，路由消息，保留 Agent Card，并在投递发现消息时附加连接状态。 |

```mermaid
graph LR
    subgraph "客户端 Agent（请求方）"
        CA1[Agent A]
        CA2[Agent B]
    end

    subgraph "EMQX Broker"
        B[A2A Registry + 消息路由]
    end

    subgraph "服务 Agent（响应方）"
        SA1[Agent X]
        SA2[Agent Y]
        SA3[Agent Z]
    end

    CA1 -- "发现 / 请求" --> B
    CA2 -- "发现 / 请求" --> B
    B -- "响应 / 事件" --> CA1
    B -- "响应 / 事件" --> CA2
    B -- "请求" --> SA1
    B -- "请求" --> SA2
    B -- "请求" --> SA3
    SA1 -- "注册 / 响应" --> B
    SA2 -- "注册 / 响应" --> B
    SA3 -- "注册 / 响应" --> B
```

## Agent 标识

建议使用反向域名（如 `com.example`）作为组织标识 `org_id`，使用团队或部署环境名称作为单元标识 `unit_id`，并为每个 Agent 分配在该单元内唯一的 `agent_id`。

Agent 的 MQTT 客户端 ID 格式为 `{org_id}/{unit_id}/{agent_id}`，例如 `com.example/factory-a/iot-ops-agent-001`。各部分以斜杠分隔，每部分必须匹配 `^[A-Za-z0-9_.-]+$`，不能包含斜杠、通配符或空白字符。

通过 MQTT 发布 Agent Card 时，EMQX 会检查发布者的客户端 ID 是否与发现主题中的三个标识一致。还需[将客户端 ID 与认证身份绑定](../../../guides/access-control/authn/authn.md#通过认证结果覆盖客户端-id)，防止其他客户端冒用相同的标识。

<span id="主题模型"></span>

## 主题与发现范围

| 主题 | 用途 |
| --- | --- |
| `$a2a/v1/discovery/{org_id}/{unit_id}/{agent_id}` | 以保留消息形式发布 Agent Card。 |
| `$a2a/v1/request/{org_id}/{unit_id}/{agent_id}` | 向指定 Agent 发送任务请求。 |
| `$a2a/v1/reply/{org_id}/{unit_id}/{agent_id}/{suffix}` | 推荐的回复主题格式。实际回复地址由请求中的 **Response Topic** 属性指定。 |
| `$a2a/v1/event/{org_id}/{unit_id}/{agent_id}` | 主动发布事件。 |
| `$a2a/v1/request/{org_id}/{unit_id}/pool/{pool_id}` | 可选。通过共享订阅在池内分发任务。 |

在访问权限允许的范围内，订阅 `$a2a/v1/discovery/com.example/+/+` 可发现整个组织的 Agent，订阅 `$a2a/v1/discovery/com.example/factory-a/+` 可将范围限定在一个单元。新订阅会收到匹配的保留消息。向同一发现主题发布新的有效卡片会替换原卡片。

<span id="agent-card"></span>

## Agent Card 字段

[注册指南](./manage-agents.md#准备-agent-card)提供了完整示例。EMQX 6.3.4 内置的 Schema 要求提供以下顶层字段。

| 字段 | 要求 |
| --- | --- |
| `name`、`description`、`version` | 字符串，分别表示 Agent 的名称、描述和实现版本。 |
| `supportedInterfaces` | 接口数组，每项必须包含 `url`、`protocolBinding` 和 `protocolVersion`。 |
| `capabilities` | 对象，描述支持的可选能力，如流式响应（`streaming`）。 |
| `defaultInputModes`、`defaultOutputModes` | 由媒体类型字符串组成的数组。 |
| `skills` | 技能数组，每项必须包含 `id`、`name`、`description` 和 `tags`。 |

Schema 校验只检查文档结构，不会连接声明的 URL 或验证技能是否可用。仅含 `name`、`description`、`version`、`url` 和 `skills` 的旧版卡片无法通过校验。有关安全方案和扩展字段，请参见 [A2A 规范](https://a2a-protocol.org/latest/specification/)，并确认字段与当前 Schema 和双方的协议版本兼容。

## Agent 在线状态

Agent 断开连接后，保留的 Agent Card 仍可用于发现。EMQX 在投递发现消息时查询原发布者的客户端 ID，并设置以下 MQTT 5 用户属性。

| 用户属性 | 值 |
| --- | --- |
| `a2a-status` | 对应的 MQTT 连接存在时为 `online`，否则为 `offline`。 |
| `a2a-status-source` | `emqx`。EMQX 在投递时替换消息中原有的这两个状态属性。 |

连接状态变化不会自动触发向已有订阅者重新发布卡片。通过 CLI 注册的 Agent 在对应客户端连接前显示为离线。即使连接在线，Agent 应用也可能无法响应。

为主动通知订阅者异常离线，传输规范建议在发现主题上设置保留遗嘱消息，使用 QoS 1，以完整的 Agent Card 为载荷，并设置 `a2a-status=offline` 和 `a2a-status-source=lwt`。正常关闭前，Agent 可以先重新发布带离线状态的卡片。EMQX 投递时仍以当时的连接状态为准。遗嘱载荷在 CONNECT 时确定。如果卡片更新后原遗嘱已不适用，请更新遗嘱并重新连接。

## 请求与回复及任务状态

1. 请求方先订阅自己的回复主题。
2. 请求方向响应方的请求主题发布消息，设置 MQTT 5 的 **Response Topic** 和 **Correlation Data** 属性。传输规范建议使用 QoS 1。
3. 响应方向指定的回复主题发送结果，在每条回复或流式更新中原样返回关联数据。
4. 请求方只接受与请求匹配的回复，并处理超时和协议错误。收到 PUBACK 不代表任务已完成。

| 标识 | 生命周期与用途 |
| --- | --- |
| MQTT Correlation Data | 用于一次请求和回复的匹配。每次发布时生成新值，包括重试。 |
| `Task.id` / `Message.task_id` | 标识整个逻辑任务。基础 A2A 协议由响应方生成任务 ID，而此 MQTT 传输规范要求请求方在首次请求前生成 UUIDv4，后续操作复用该 ID。 |
| `Task.context_id` / `Message.context_id` | 关联同一会话中的多个任务，不用于确认消息投递。 |

响应方应对重复的任务创建请求去重，并按恢复策略持久化必要状态。仅靠 MQTT QoS 无法保证设备操作只执行一次。

<span id="交互模式"></span>

## 高级交互模式

| 模式 | 设计要点 |
| --- | --- |
| 流式响应 | 持续匹配状态和产物更新，直到任务进入终态。分别设置空闲超时和总超时。 |
| 多轮对话 | 相关任务使用相同的上下文标识，按 A2A 规范恢复中断的任务。 |
| 共享池分发 | 使用共享订阅分配任务。记录返回的 `a2a-responder-agent-id`，将后续操作发送给对应的响应方。 |
| 任务移交 | 响应方可通过 `a2a-responder-agent-id` 指定另一个 Agent。保持任务 ID 不变，后续使用最新的响应方标识。 |
| OAuth 2.0 Bearer 令牌 | 仅通过 TLS 传输请求级用户属性 `a2a-authorization`。响应方必须验证令牌，且不得在回复中返回令牌。 |
| 端到端加密 | 双方可约定使用可选的 `ubsp-v1` 安全规范。注册卡片不会为 Agent 实现加密或密钥验证。 |

有关载荷、重试、共享池和安全要求，请参见[传输规范](https://www.emqx.com/mqtt-for-ai/a2a-over-mqtt/specification/0.1/basic/mqtt_transport.html)。

## 挂载点与命名空间

A2A Registry 只识别无前缀或仅带一层前缀的发现主题。其他挂载点可能使消息按普通 MQTT 消息处理。使用命名空间前缀时，可在 CLI 中通过 `--namespace` 指定命名空间。通过管理接口注册前，请先创建对应的托管命名空间。

MQTT 客户端 ID 仍须符合 `{org_id}/{unit_id}/{agent_id}` 格式。如果命名空间设置自动为客户端 ID 添加租户前缀，Registry 的身份校验可能失败。请检查[命名空间设置](../../../guides/multi-tenancy/namespace-global-settings.md)、实际生效的客户端 ID 和挂载后的主题，并按实际策略验证注册、发现和租户隔离。

<span id="示例工作流-工厂告警响应"></span>

## 示例：诊断工厂告警

监控 Agent 和维修 Agent 分别注册卡片。监控 Agent 在 `factory-a` 中发现维修 Agent，订阅专用回复主题，然后生成新的任务 ID，发送电机 `line-7` 的异常振动告警。维修 Agent 返回分析进度和轴承磨损的诊断结果，每次回复均携带任务 ID 和原请求的关联数据。监控 Agent 收到匹配的终态回复后才记录任务完成。

```mermaid
sequenceDiagram
    participant M as 监控 Agent
    participant E as EMQX Broker
    participant R as 维修 Agent

    M->>E: 发布 Agent Card（保留消息）
    R->>E: 发布 Agent Card（保留消息）
    M->>E: 订阅 $a2a/v1/discovery/com.example/factory-a/+
    E-->>M: 推送维修 Agent 的 Card（a2a-status=online）
    M->>E: 订阅回复主题
    M->>E: 发布任务请求（Response Topic + Correlation Data + Task.id）
    E->>R: 转发请求
    R-->>E: 流式更新："正在分析振动特征..."
    E-->>M: 转发更新
    R-->>E: 流式更新："completed — 检测到轴承磨损"
    E-->>M: 转发最终更新
```

下一步，请参见[注册和管理 A2A Agent](./manage-agents.md)。
