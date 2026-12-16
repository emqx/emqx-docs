# 将 PI Connector for MQTT 连接到 EMQX

使用 EMQX 作为现有 AVEVA PI Connector for MQTT 部署的 MQTT 服务端。PI Connector 作为 MQTT 客户端订阅主题，将其支持的 Sparkplug 消息写入 PI System。

如果设备发布普通 JSON，可以[使用 HTTP Server Sink 将 OMF 数据发送到 PI Web API](../integrations/aveva-pi-system/send.md)。如果部署的是 AVEVA Adapter for MQTT，请按照已安装版本的文档配置载荷格式和数据选择。

## 前提条件

- 准备可运行的 PI Connector for MQTT，并配置 PI System 写入目标。支持的 Sparkplug 消息和数据源配置以已安装版本的文档为准。
- 准备可发布已知指标的 Sparkplug 客户端，并确认 PI Connector 所在主机可以访问 EMQX 的 MQTT 监听器。

## 配置 EMQX

1. 在 Dashboard 中进入**管理** -> **监听器**，确认监听地址和端口。生产环境请使用 [MQTT over TLS 监听器](../tls/enable.md)，并配置 PI Connector 信任 EMQX 的服务端证书。
2. 进入**访问控制** -> **认证**，在密码认证后端创建专用用户，例如 `pi-connector`。
3. 进入**访问控制** -> **授权**，允许该用户订阅所需的 Sparkplug 主题过滤器。例如，测试组名为 `FactoryA` 时，使用 `spBv1.0/FactoryA/#`。将其他访问权限限制在部署所需的操作范围内。

## 配置 PI Connector

在 PI Data Collection Manager 中配置 PI Connector 的 MQTT 数据源，填写 EMQX 主机、监听端口和专用用户凭据。参照 [AVEVA 数据源配置指南](https://docs.aveva.com/bundle/pi-connector-administration/page/1011362.html)和已安装版本的说明，选择要采集的 Sparkplug 数据。在 EMQX 授权规则中使用 `spBv1.0/FactoryA/#`，授予测试组的订阅权限。如果当前版本提供客户端 ID 设置，请使用唯一值，例如 `pi-connector-01`。使用 TLS 时，请配置 PI Connector 信任签发 EMQX 服务端证书的 CA。

## 验证数据采集

1. 启动 PI Connector。在 EMQX Dashboard 中进入**监控** -> **客户端**，确认 PI Connector 以预期身份连入 EMQX。
2. 启动或重启测试用的 Sparkplug 发布客户端，使其发送相应的 Birth 消息，再向配置的数据主题发布一条变化后的读数。
3. 在 PI System Explorer、PI Vision 或 PI DataLink 中，根据配置的点名前缀、连接器名称、数据源名称、Sparkplug 命名空间、组 ID、节点 ID、设备指标所用的设备 ID 及指标名称查找 PI 点。确认指标值和时间戳符合预期。如果未收到数据，请检查客户端的订阅、发布客户端所属的组及其标识，以及 PI Connector 的数据源和写入目标配置。请参见 [AVEVA 的 PI 点命名规则](https://docs.aveva.com/bundle/pi-connector-for-mqtt-sparkplug/page/1010371.html)。

有关 EMQX 如何处理 Sparkplug 消息，请参见 [Sparkplug B](../integrations/data-quality/sparkplug.md)。有关 PI Connector 和 Adapter 的输入格式差异，请参见 [AVEVA 对 PI Connector for MQTT 格式支持的说明](https://pisystem.feedback.aveva.com/ideas/PICNCTRS-I-158)。
