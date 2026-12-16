# 使用 Apache NiFi 连接 EMQX

将 Apache NiFi 作为 MQTT 客户端连接到 EMQX。本例通过 `PublishMQTT` 发布测试 FlowFile，再通过 `ConsumeMQTT` 接收消息，并用独立的 MQTT 客户端验证两个方向。

## 前提条件

- 准备已运行的 EMQX 和 NiFi 可访问的 MQTT 监听器。NiFi 和 EMQX 在同一主机运行时，本例使用 `tcp://localhost:1883`。如果使用容器或远程部署，请填写 NiFi 可访问的服务端地址。
- 如果 EMQX 要求认证，请创建 NiFi 客户端凭据。如果启用了授权，请允许该客户端发布和订阅 `nifi/demo/logs`，并为测试客户端授予同一主题的访问权限。
- 截图使用 NiFi 2.6.0。请为该版本安装 Java 21，并通过 `java -version` 检查版本。使用其他 NiFi 版本时，请核对其 Java 要求。

## 启动 Apache NiFi

1. 从 [Apache NiFi 下载页面](https://nifi.apache.org/download/)下载并解压二进制发行包。需要较早版本时，请使用下载页面上的归档入口。
2. 在解压后的目录中配置单用户凭据，并启动 NiFi。密码至少为 12 个字符，执行前请替换两个占位值。

   ```bash
   ./bin/nifi.sh set-single-user-credentials 'your-nifi-user' 'your-nifi-password'
   ./bin/nifi.sh start
   ```

3. 打开 `https://localhost:8443/nifi` 并登录。如果远程实例监听在回环地址，可建立 SSH 隧道，再在本地打开同一 URL。

   ```bash
   ssh -N -L 8443:localhost:8443 your-user@your-nifi-host
   ```

多人使用的部署请参照 [NiFi 管理指南](https://nifi.apache.org/nifi-docs/administration-guide.html)配置 HTTPS，并使用与访问 NiFi 时所用主机名匹配的证书。

## 构建 MQTT 数据流

1. 在画布中添加 **GenerateFlowFile**、[**PublishMQTT**](https://nifi.apache.org/components/org.apache.nifi.processors.mqtt.PublishMQTT/)、[**ConsumeMQTT**](https://nifi.apache.org/components/org.apache.nifi.processors.mqtt.ConsumeMQTT/) 和 **LogAttribute**。
2. 在 **GenerateFlowFile** 中将 **Data Format** 设为 **Text**、**Unique FlowFiles** 设为 `false`、**Custom Text** 设为 `nifi-generated-test`。在 **Scheduling** 下将 **Run Schedule** 设为 `5 sec`。将它的 `success` 关系连接到 **PublishMQTT**。
3. 配置两个 MQTT 处理器。

   | 设置 | PublishMQTT | ConsumeMQTT |
   | --- | --- | --- |
   | Broker URI | `tcp://localhost:1883` | `tcp://localhost:1883` |
   | Client ID | `nifi-demo-pub` | `nifi-demo-sub` |
   | Topic / Topic Filter | `nifi/demo/logs` | `nifi/demo/logs` |
   | MQTT Specification Version | MQTT 5 | MQTT 5 |
   | Quality of Service (QoS) | `1` | `1` |

   如果监听器要求认证，请填写 **Username** 和 **Password**。将 **ConsumeMQTT** 的 **Record Reader** 留空，以原样转发消息载荷。

4. 将 **ConsumeMQTT** 的 `Message` 关系连接到 **LogAttribute**，并启用 **Log Payload** 以记录测试消息的载荷。在此测试流程中，为 **PublishMQTT**、**ConsumeMQTT** 和 **LogAttribute** 未使用的关系设置自动终止。生产流程应将失败消息路由到相应的处理节点。

下图为 NiFi 2.6.0 中的四个处理器。图中的流程还将发布端输出和解析失败关系连接到了 **LogAttribute**。

![NiFi 画布中的 GenerateFlowFile、PublishMQTT、ConsumeMQTT 和 LogAttribute](./assets/apache_nifi_example.png)

## 验证发布和订阅

1. 点击 **LogAttribute** 和 **ConsumeMQTT** 的 **Start**，确认两者处于 **Running** 状态。使用 [MQTTX](https://mqttx.app/) 连接同一个 EMQX 服务端并订阅 `nifi/demo/logs`。
2. 依次启动 **PublishMQTT** 和 **GenerateFlowFile**。确认 MQTTX 收到 `nifi-generated-test`。
3. 使用 MQTTX 向同一主题发布 `mqttx-to-nifi-test`。确认 **ConsumeMQTT** 输出 FlowFile，并在 `logs/nifi-app.log` 中找到对应的 `mqttx-to-nifi-test` 载荷。测试结束后停止 **GenerateFlowFile**。

## 通过 TLS 连接 EMQX

使用 `ssl://broker.example.com:8883` 等 TLS 监听器时，为两个 MQTT 处理器配置共享的 **SSL Context Service**。NiFi 支持 `tcp`、`ssl`、`ws` 和 `wss`，请选择与 EMQX 监听器匹配的协议。

1. 获取签发 EMQX 服务端证书的 CA 证书，并在 NiFi 主机上将其导入 JKS 信任库。

   ```bash
   keytool -importcert -alias emqx-ca -file emqx-ca.crt \
     -keystore truststore.jks -storetype JKS
   ```

2. 创建 **StandardRestrictedSSLContextService**，设置 **Truststore Filename**、**Truststore Password** 和 **Truststore Type**（`JKS`）。使用 NiFi 可读取的路径，然后启用该服务。
3. 在两个 MQTT 处理器的 **SSL Context Service** 中选择此服务，并更新 **Broker URI**。使用与 EMQX 服务端证书匹配的主机名。如果监听器要求双向 TLS，还需在该服务的密钥库设置中配置客户端证书和私钥。
