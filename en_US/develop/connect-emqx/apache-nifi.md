# Use Apache NiFi with EMQX

Connect Apache NiFi to EMQX as an MQTT client. In this example, NiFi publishes a test FlowFile through `PublishMQTT` and receives it through `ConsumeMQTT`. An independent MQTT client verifies each direction.

## Before You Begin

- Prepare a running EMQX broker and an MQTT listener reachable from NiFi. The example uses `tcp://localhost:1883` for NiFi and EMQX running on the same host. For a container or remote installation, use the broker address reachable from NiFi.
- If EMQX requires authentication, create a NiFi client credential. If authorization is enabled, allow this client to publish and subscribe to `nifi/demo/logs`. Give your test client permission to use the same topic.
- Install Java 21 for the NiFi 2.6.0 setup shown in the screenshots, and check it with `java -version`. For another NiFi version, check its Java requirements.

## Start Apache NiFi

1. Download and extract a binary distribution from the [Apache NiFi download page](https://nifi.apache.org/download/). For an older release, use the archive linked from that page.
2. From the extracted directory, configure the single-user credentials and start NiFi. Use a password of at least 12 characters and replace both placeholder values.

   ```bash
   ./bin/nifi.sh set-single-user-credentials 'your-nifi-user' 'your-nifi-password'
   ./bin/nifi.sh start
   ```

3. Open `https://localhost:8443/nifi` and sign in. For a remote instance listening on loopback, use an SSH tunnel and open the same URL locally.

   ```bash
   ssh -N -L 8443:localhost:8443 your-user@your-nifi-host
   ```

For a shared deployment, follow the [NiFi administration guide](https://nifi.apache.org/nifi-docs/administration-guide.html) to configure HTTPS with a certificate that matches the hostname you use to access NiFi.

## Build the MQTT Flow

1. Add **GenerateFlowFile**, [**PublishMQTT**](https://nifi.apache.org/components/org.apache.nifi.processors.mqtt.PublishMQTT/), [**ConsumeMQTT**](https://nifi.apache.org/components/org.apache.nifi.processors.mqtt.ConsumeMQTT/), and **LogAttribute** to the canvas.
2. In **GenerateFlowFile**, set **Data Format** to **Text**, **Unique FlowFiles** to `false`, and **Custom Text** to `nifi-generated-test`. Under **Scheduling**, set **Run Schedule** to `5 sec`. Connect its `success` relationship to **PublishMQTT**.
3. Configure both MQTT processors.

   | Setting | PublishMQTT | ConsumeMQTT |
   | --- | --- | --- |
   | Broker URI | `tcp://localhost:1883` | `tcp://localhost:1883` |
   | Client ID | `nifi-demo-pub` | `nifi-demo-sub` |
   | Topic / Topic Filter | `nifi/demo/logs` | `nifi/demo/logs` |
   | MQTT Specification Version | MQTT 5 | MQTT 5 |
   | Quality of Service (QoS) | `1` | `1` |

   Enter **Username** and **Password** if the listener requires them. Leave **Record Reader** unset in **ConsumeMQTT** to forward the original payload.

4. Connect the **ConsumeMQTT** `Message` relationship to **LogAttribute**, and enable **Log Payload** for the sample messages. In this test flow, auto-terminate the unused relationships on **PublishMQTT**, **ConsumeMQTT**, and **LogAttribute**. For a production flow, route failures to an appropriate handler.

The following NiFi 2.6.0 screenshot shows the same four processors. It additionally routes publisher output and the parse-failure relationship to **LogAttribute**.

![NiFi canvas showing GenerateFlowFile, PublishMQTT, ConsumeMQTT, and LogAttribute](./assets/apache_nifi_example.png)

## Verify Publishing and Subscribing

1. Click **Start** for **LogAttribute** and **ConsumeMQTT** and confirm that both are **Running**. In [MQTTX](https://mqttx.app/), connect to the same broker and subscribe to `nifi/demo/logs`.
2. Start **PublishMQTT**, then **GenerateFlowFile**. Verify that MQTTX receives `nifi-generated-test`.
3. Publish `mqttx-to-nifi-test` to the same topic from MQTTX. Verify that **ConsumeMQTT** produces a FlowFile and that `logs/nifi-app.log` contains the distinct payload `mqttx-to-nifi-test`. Stop **GenerateFlowFile** when the test is complete.

## Connect NiFi to EMQX over TLS

For a TLS listener such as `ssl://broker.example.com:8883`, configure a shared **SSL Context Service** for both MQTT processors. NiFi supports `tcp`, `ssl`, `ws`, and `wss` broker URI schemes. Use the scheme supported by the selected EMQX listener.

1. Obtain the CA certificate that signed the EMQX server certificate. Import it into a JKS truststore on the NiFi host.

   ```bash
   keytool -importcert -alias emqx-ca -file emqx-ca.crt \
     -keystore truststore.jks -storetype JKS
   ```

2. Create a **StandardRestrictedSSLContextService** and set **Truststore Filename**, **Truststore Password**, and **Truststore Type** (`JKS`). Use a path readable by NiFi. Enable the service.
3. Select it in **SSL Context Service** on both MQTT processors and update **Broker URI**. Use a broker hostname that matches its server certificate. If the listener requires mutual TLS, also configure the client certificate and private key through the service's keystore settings.
