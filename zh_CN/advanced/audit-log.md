# 审计日志

审计日志（Audit Log）功能让您实时跟踪 EMQX 集群的重要操作变更，是企业用户遵守合规要求、确保数据安全的关键工具。EMQX 审计日志支持记录来自 [Dashboard](../getting-started/dashboard-ee.md) 、[REST API](../advanced/http-api.md) 以及 [命令行](../advanced/cli.md) 的变更性操作，例如 Dashboard 用户登录，对客户端、访问控制以及数据集成等资源的修改。而指标获取、客户端列表查询等只读操作则不会被记录。通过审计日志，企业用户可以方便地查看谁通过何种方式，在何时执行了哪些关键操作，以实现运营过程中的合规性和安全性审计。

::: warning 注意

命令行操作的审计日志可能包含敏感信息，在发送到日志收集器时需要谨慎操作。建议过滤日志内容或使用加密传输方式，避免未经授权的信息泄露。

:::

## 启用审计日志

审计日志默认是禁用的，您可以在**通用** -> **审计日志**页面中启用审计日志，也可以通过[模块](../modules/audit.md)进行管理。

启用时需要配置以下参数：

- **单节点储存最大日志条数**：储存的日志条数上限，默认值为 `5000`。一旦存储的日志条数达到预设的上限，将自动删除该节点内最早记录的一条日志，以腾出位置存储新的日志。通过这种方式控制每个节点内日志数量，防止日志占用过多资源影响性能。
- **忽略上报高频事件**（`ignore_high_frequency_events`）：在 e4.4.39 之前，此配置默认为 `true`，会忽略通过 REST API 执行的发布、订阅、取消订阅和踢除客户端等高频操作。如需在这些版本中记录高频事件，请设为 `false`。从 e4.4.39 开始，此配置不再生效。EMQX 会将符合条件的事件分流到[专用审计日志](#采集和监控审计日志)，达到限额或写入失败时可能丢失记录。
- **记录请求体的最大字节数**（`request_body_max`）：从 e4.4.39 开始支持，默认值为 `64KB`（64 KiB）。解码后的请求体（`params`）超过此上限时，审计记录会用 `too_large` 占位。构建记录时使用的 8 KiB 共享预算可能更早截断内容，编码后的事件大小上限为 16 KiB。文件上传和备份数据操作的请求体不记录。

## 在 Dashboard 中查看审计日志

启用审计日志后，可以在 Dashboard 中查看普通审计记录，或通过 REST API 查询。在 e4.4.39 之前，EMQX 也会将操作记录写入 `data/audit/` 下的 `audit.log` 轮转文件。从 e4.4.39 开始，高频事件以及认证采样记录和汇总与普通审计记录分开存储。已完成的独立登录仍记入普通审计历史。

操作列表中包含以下信息：

- **操作时间**：该条操作记录发生的时间。
- **信息**：操作的简要信息，包括操作的组件、操作名称。
- **操作来源**：包括操作来源以及操作者，操作来源有**Dashboard**，**REST API**，**CLI**。对应的操作者分别为 Dashboard 登录用户，调用 REST API 的 AppID（应用 ID），以及发起操作的节点。
- **IP**：操作发起者的 IP 地址。如果操作来源为 CLI，该字段为空。
- **操作结果**：操作是否成功或失败。

操作列表页面如下图所示：

![Audit Log 列表](./assets/audit-log-list.png)

## 采集和监控审计日志

从 e4.4.39 开始，请采集每个节点 `data/audit/` 目录下的以下文件及其轮转文件：

- `audit.log` 记录普通审计事件，包括已完成的独立登录。
- `audit_hf.log` 记录通过 HTTP API 执行的 MQTT 发布、订阅和取消订阅操作，包括批量请求。
- `audit_hf_critical.log` 记录踢除客户端的操作，有独立的容量和轮转设置。
- `audit_auth.log` 记录 HTTP 认证失败和 MFA 中间步骤的采样明细及汇总。

EMQX 会限制审计队列的容量。每个节点通过令牌桶对普通高频事件限速，每秒补充 200 个令牌，桶容量为 200 个。每条事件消耗一个令牌，因此短时突发可能使某个 1 秒窗口内的事件数超过 200 条。每个节点在滚动的 60 秒窗口内最多采样 20 条认证事件，并按事件类型分配额度。过载或写入失败时可能丢失记录。

运行 `emqx ctl audit_status` 可查看队列用量和写入失败情况。运行 `emqx ctl audit_export_stats` 可按节点导出进入统计阶段的普通和高频操作计数，包括成功和失败的操作。计数涵盖关键高频操作，排除认证活动和在统计前被抑制的事件，无法据此判断实际落盘条数。

## 审计日志格式

当您通过 REST API 获取审计日志或通过日志文件查看日志内容，您会发现对于来自不同操作方式的操作记录，审计日志消息的格式中包含的字段有所不同。

### Dashboard 或 REST API 操作记录

记录来自 Dashboard 或 REST API 操作的审计日志包含操作用户、操作对象和操作结果等信息。通过 REST API 与日志文件获取的操作记录示例如下：

:::: tabs type:card

::: tab REST API

REST API 获取的记录示例：

```json
{
  "source_type": "dashboard",
  "source_ip": "127.0.0.1",
  "source": "admin",
  "operation_type": "apps",
  "operation_result": "success",
  "operation_name": "update_app",
  "node": "emqx@127.0.0.1",
  "http_user_agent": "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/118.0.0.0 Safari/537.36",
  "http_status_code": 200,
  "http_request": {
    "version": "HTTP/1.1",
    "scheme": "http",
    "qs": "",
    "port": 18083,
    "path": "/api/v4/apps/19e0bbf77174",
    "params": {
      "status": false,
      "name": "my-server",
      "expired": "undefined",
      "desc": "",
      "app_id": "19e0bbf77174"
    },
    "method": "PUT",
    "host": "localhost",
    "headers": {},
    "has_body": true,
    "body_length": 91,
    "bindings": {
      "appid": "19e0bbf77174"
    }
  },
  "http_method": "PUT",
  "failure_reason": "",
  "duration_ms": 1,
  "created_at": "2023-10-31T15:36:51.081452+08:00",
  "cli_args": ""
}
```

:::

::: tab 日志文件

日志文件记录示例：

```bash
2023-10-31T15:36:51.081452+08:00 {"source_type":"dashboard","source_ip":"127.0.0.1","source":"admin","operation_type":"apps","operation_result":"success","operation_name":"update_app","node":"emqx@127.0.0.1","http_user_agent":"Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/118.0.0.0 Safari/537.36","http_status_code":200,"http_request":{"version":"HTTP/1.1","scheme":"http","qs":"","port":18083,"path":"/api/v4/apps/19e0bbf77174","params":{"status":false,"name":"my-server","expired":"undefined","desc":"","app_id":"19e0bbf77174"},"method":"PUT","host":"localhost","headers":{},"has_body":true,"body_length":91,"bindings":{"appid":"19e0bbf77174"}},"http_method":"PUT","duration_ms":1,"created_at":1698737811081452}
```

:::

::::

### 命令行操作记录

记录命令行操作的审计日志包含执行的命令、调用参数等信息。通过 REST API 与日志文件获取的操作记录示例如下：

:::: tabs type:card

::: tab REST API

REST API 获取的记录示例：

```json
{
  "source_type": "cli",
  "source_ip": "",
  "source": "",
  "operation_type": "listeners",
  "operation_result": "success",
  "operation_name": "emqx_mgmt_cli-listeners",
  "node": "emqx@127.0.0.1",
  "http_user_agent": "",
  "http_status_code": "",
  "http_request": "",
  "http_method": "",
  "failure_reason": "ok",
  "duration_ms": 14,
  "created_at": "2023-10-31T15:35:50.280458+08:00",
  "cli_args": ["listeners", "stop", "mqtt:ssl:external"]
}
```

:::

::: tab 日志文件

日志文件记录示例：

```bash
2023-10-31T15:35:50.280458+08:00 {"source_type":"cli","operation_type":"listeners","operation_result":"success","operation_name":"emqx_mgmt_cli-listeners","node":"emqx@127.0.0.1","failure_reason":"ok","duration_ms":14,"created_at":1698737750280458,"cli_args":["listeners","stop","mqtt:ssl:external"]}
```

:::

::::
