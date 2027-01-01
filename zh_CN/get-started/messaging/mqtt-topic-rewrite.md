# 主题重写

如果设备无法修改发布或订阅的主题，可以在 EMQX 中配置主题重写。EMQX 通过主题过滤器选择规则，用正则表达式提取所需的值，再生成目标主题。

主题重写规则的变更仅影响后续匹配规则的发布、订阅和取消订阅操作。在生产环境中应用变更前，请备份当前[配置](../../guides/configuration/configuration.md)中的 `rewrite` 数组，并在测试环境中验证主题映射。

## 配置主题重写规则

以下规则仅重写发布主题，将 `legacy/device1/temperature` 映射为 `factory/device1/temperature`。订阅者直接订阅新主题。

```hocon
rewrite = [
  {
    action = publish
    source_topic = "legacy/+/temperature"
    re = "^legacy/([^/]+)/temperature$"
    dest_topic = "factory/$1/temperature"
  }
]
```

更新数组会替换整个列表，请保留仍需使用的规则，确保各节点的启动配置一致，并检查运行时配置是否覆盖了启动配置。

::: warning 主题权限
EMQX 在重写前检查客户端对原主题的发布和订阅权限。重写操作不会对目标主题再次执行授权检查。请确认每条映射都不会让客户端访问超出权限范围的消息。
:::

## 使用 MQTTX CLI 验证映射

在第一个终端中使用 [MQTTX CLI](../../develop/clients/test-clients.md) 订阅新主题，等待订阅成功。示例使用本机的 EMQX，请根据部署环境调整地址、认证凭据和 TLS 设置。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i rewrite-reader \
  -t factory/device1/temperature -q 1 -v
```

在另一个终端中向原主题发布消息。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i legacy-device1 \
  -t legacy/device1/temperature -q 1 -m rewritten-reading-001
```

确认订阅者在 `factory/device1/temperature` 上收到 `rewritten-reading-001`。按 Ctrl+C 停止订阅客户端。将两条命令中的主题都改为 `legacy/device1/humidity`，再次测试，确认未匹配规则的消息仍使用原主题。测试后停止订阅客户端。

## 设置规则字段和优先级

| 字段 | 说明 |
| --- | --- |
| `action` | `publish` 匹配 PUBLISH 报文，`subscribe` 匹配 SUBSCRIBE 和 UNSUBSCRIBE 报文，`all` 匹配以上三类报文。 |
| `source_topic` | 用于选择规则的 MQTT 主题过滤器。 |
| `re` | 过滤器匹配后使用的正则表达式。请对 HOCON 双引号字符串中的反斜杠进行转义。 |
| `dest_topic` | 目标主题模板。`$1`、`$2` 等变量依次引用正则表达式的捕获组。仅当客户端 ID 或用户名已定义且非空时，EMQX 才会替换对应的 `${clientid}` 或 `${username}`。 |

如果目标主题模板使用 `${username}`，请确保客户端提供非空用户名。缺少用户名时，EMQX 不会自动选择安全的备用主题。

EMQX **从后往前**检查适用于当前操作的规则，找到第一个匹配的主题过滤器后即停止查找。若正则表达式不匹配，EMQX 保留原主题，不再尝试其他规则。若匹配成功，EMQX 只重写一次。

对于[共享订阅](../../develop/mqtt/shared-subscriptions.md)，EMQX 保留共享组前缀。例如，客户端订阅或取消订阅 `$share/group/t/1` 时，只有 `t/1` 参与匹配和重写。[自动订阅](../../develop/mqtt/auto-subscribe.md)在 `hardened` 模式下执行订阅钩子，在 `legacy` 模式下跳过这些钩子。

<a id="示例"></a>

## 处理重叠规则

以下示例中，最后一条规则优先于匹配范围更广的 `x/#` 规则。

```hocon
rewrite = [
  {
    action = all
    source_topic = "y/+/z/#"
    re = "^y/(.+)/z/(.+)$"
    dest_topic = "y/z/$2"
  }
  {
    action = all
    source_topic = "x/#"
    re = "^x/y/(.+)$"
    dest_topic = "z/y/x/$1"
  }
  {
    action = all
    source_topic = "x/y/+"
    re = "^x/y/([0-9]+)$"
    dest_topic = "z/y/$1"
  }
]
```

| 原主题过滤器 | 实际订阅 | 原因 |
| --- | --- | --- |
| `y/def` | `y/def` | 没有匹配的过滤器。 |
| `y/a/z/b` | `y/z/b` | 第一条规则捕获 `a` 和 `b`，`$2` 引用 `b`。 |
| `x/1/2` | `x/1/2` | 匹配 `x/#`，但不匹配其正则表达式。 |
| `x/y/2` | `z/y/2` | 最后一条规则捕获数字 `2`。 |
| `x/y/z` | `x/y/z` | 匹配最后一条规则的过滤器，但 `z` 不是数字。EMQX 不再尝试 `x/#`。 |

## 排查问题和回滚变更

- 检查规则顺序、过滤器、正则表达式、捕获组和目标主题。在日志中查找 `rewrite_rule_re_compile_failed`。规则增多可能增加每次操作需要检查的过滤器数量，请在实际负载下评估性能。
- 结合[保留消息](../../develop/mqtt/retained-messages.md)和[延迟发布](../../develop/mqtt/delayed-publish.md)使用时，请验证完整的投递流程。EMQX 在重写前解析 `$delayed/`，因此需要延迟发布时，请在原始发布主题中指定该前缀。
- 修改订阅映射前，先在旧规则仍然生效时取消订阅，修改后再重新订阅。恢复原规则数组只影响后续操作，不会撤销已有订阅、保留值或已投递的消息。测试后请恢复原规则。
