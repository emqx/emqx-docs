---
description: "Forward MQTT messages to TopicTest. An optional second rule records client connection and disconnection events."
---

# Send MQTT Messages to RocketMQ

Forward MQTT messages to `TopicTest`. An optional second rule records client connection and disconnection events.

## Before You Begin

- An existing EMQX Enterprise deployment and a Dashboard account that can create Connectors, rules, and Actions (Sinks).
- Prepare a RocketMQ NameServer and broker reachable from EMQX, with permission to publish to the target topic. Use a separate test destination and credentials with access to it.
- Allow the connection from every EMQX node that runs this integration. `127.0.0.1` in a connector means that EMQX node or container, not your laptop. For separate containers, use a shared network and service name; for a host service, use an address reachable from the container.
- Install [MQTTX CLI](https://mqttx.app/cli) on the machine where you run the test commands. The commands below assume your EMQX MQTT listener is reachable there at `127.0.0.1:1883`; supply your listener address, TLS settings, and credentials when different.

Use this Docker setup only on an isolated test host; it publishes NameServer and broker ports to the host network. Restrict access with your test network or firewall. Set `brokerIP1` to an address reachable by **both EMQX and the verification consumer**. NameServer returns the advertised Broker address to clients. Confirm that both clients can also reach the Broker port at that address.

## Install RocketMQ

1. Prepare a docker-compose file, `rocketmq.yaml`, to set up the RocketMQ.

   ```yaml
   version: '3.9'

   services:
     mqnamesrv:
       image: apache/rocketmq:4.9.4
       container_name: rocketmq_namesrv
       ports:
         - 9876:9876
       volumes:
         - ./rocketmq/logs:/opt/logs
         - ./rocketmq/store:/opt/store
       command: ./mqnamesrv

     mqbroker:
       image: apache/rocketmq:4.9.4
       container_name: rocketmq_broker
       ports:
         - 10909:10909
         - 10911:10911
       volumes:
         - ./rocketmq/logs:/opt/logs
         - ./rocketmq/store:/opt/store
         - ./rocketmq/conf/broker.conf:/etc/rocketmq/broker.conf
       environment:
           NAMESRV_ADDR: "rocketmq_namesrv:9876"
           JAVA_OPTS: " -Duser.home=/opt"
           JAVA_OPT_EXT: "-server -Xms1024m -Xmx1024m -Xmn1024m"
       command: ./mqbroker -c /etc/rocketmq/broker.conf
       depends_on:
         - mqnamesrv
   ```

2. Prepare the folders and configurations required for running RocketMQ.

   ```bash
   mkdir rocketmq
   mkdir rocketmq/logs
   mkdir rocketmq/store
   mkdir rocketmq/conf
   ```

3. Save the below content into `rocketmq/conf/broker.conf`.

   ```bash
   brokerClusterName=DefaultCluster
   brokerName=broker-a
   brokerId=0

   brokerIP1=change me to your real IP address

   defaultTopicQueueNums=4
   autoCreateTopicEnable=true
   autoCreateSubscriptionGroup=true

   listenPort=10911
   deleteWhen=04

   fileReservedTime=120
   mapedFileSizeCommitLog=1073741824
   mapedFileSizeConsumeQueue=300000
   diskMaxUsedSpaceRatio=100
   maxMessageSize=65536

   brokerRole=ASYNC_MASTER

   flushDiskType=ASYNC_FLUSH
   ```

4. Start the server.

   ```bash
   docker compose -f rocketmq.yaml up
   ```

5. Start a consumer.

```
docker run --rm -e NAMESRV_ADDR=host.docker.internal:9876 apache/rocketmq:4.9.4 ./tools.sh org.apache.rocketmq.example.quickstart.Consumer
```

**In Linux, you should change the `host.docker.internal` to your real IP address.**

## Create a Connector

The following steps assume that you run both EMQX and RocketMQ on the local machine. If you have RocketMQ and EMQX running remotely, adjust the settings accordingly.

1. Enter the EMQX Dashboard and click **Integration** -> **Connectors**.
2. Click **Create** in the top right corner of the page.
3. On the **Create Connector** page, select **RocketMQ** and then click **Next**.
4. In the **Configuration** step, configure the following information:
   - **Connector name**: Enter a name for the connector, which should be a combination of upper and lower-case letters and numbers, for example: `my_rocketmq`.
   - **Servers**: Enter a NameServer address reachable from EMQX. Use `127.0.0.1:9876` only if EMQX can reach the NameServer through the same host loopback. For separate containers, use the service name on a shared network or a host address reachable from EMQX.
   - **Namespace**: Leave this field empty unless your RocketMQ service is configured with a namespace.
   - **AccessKey**, **SecretKey,** and **Secret Token**: Leave these fields empty or fill them according to your specific RocketMQ service configurations.
   - Leave others as the default.
5. Advanced settings (optional):  For details, see [Delivery and Failures](../delivery.md).
6. Before clicking **Create**, you can click **Test Connectivity** to test if the connector can connect to the RocketMQ server.
7. Click the **Create** button at the bottom to complete the creation of the connector. In the pop-up dialog, you can click **Back to Connector List** or click **Create Rule** to continue creating rules with Sinks to specify the data to be forwarded to the RocketMQ and record client events. For detailed steps, see [Create a Rule with RocketMQ Sink for Message Storage](#create-a-rule-with-rocketmq-sink-for-message-storage) and [Create a Rule with RocketMQ Sink for Events Recording](#create-a-rule-with-rocketmq-sink-for-events-recording).

## Create a Rule with RocketMQ Sink for Message Storage

1. Go to EMQX Dashboard, and click **Integration** -> **Rules**.

2. Click **Create** on the top right corner of the page.

3. Enter `my_rule` as the rule ID. To create a rule for message storage, enter the following statement in the **SQL Editor**, which means the MQTT messages under topic `t/#`  will be saved to RocketMQ.

   Note: If you want to specify your own SQL syntax, make sure that you have included all fields required by the Sink in the `SELECT` part.

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

   Use [the Dashboard SQL test](../rules/create.md#test-the-sql-before-adding-an-action) to check the rule with sample data.

4. Click the + **Add Action** button to define an action to be triggered by the rule. With this action, EMQX sends the data processed by the rule to RocketMQ.

5. Select `RocketMQ` from the **Type of Action** dropdown list. Keep the **Action** dropdown with the default `Create Action` value. You can also select a Sink if you have created one. This demonstration will create a new Sink.

6. Enter a name for the Sink. The name should be a combination of upper/lower case letters and numbers.

7. From the **Connector** dropdown box, select the `my_rocketmq` created before. You can also create a new Connector by clicking the button next to the dropdown box. For the configuration parameters, see [Create a Connector](#create-a-connector).

8. Fill in the following RocketMQ-specific fields:

   - **RocketMQ Topic**: Enter the topic to which messages will be forwarded, for example: `TopicTest`.
   - **Tag** (Optional): A template field that allows you to assign RocketMQ tags dynamically. The value can include placeholders that are filled at runtime using the rule SQL results, for example, `${msg_type}` or `${clientid}`.
     If this field is left empty, the message will not include a tag.
   - **Key** (Optional): A template field used to assign a key to each message. Keys let you look up messages in RocketMQ, for example, by `${device_id}` or `${username}`.
     This field also supports placeholders populated from rule SQL results.

9. In the **Message Template** field, you can customize the structure of the message payload sent to RocketMQ:

   > For the MQTT-message rule, enter `${payload}`. For the optional connection-event rule, leave the template empty to forward the full event record.
   >

   The template can be any valid string with placeholders. Examples:

   - `${id}`, `${username}`, `${clientid}`, `${timestamp}`
   - `${payload}` for MQTT-message rules; use the full rule output for connection events

   The actual value can be any string, including JSON-formatted templates. Placeholders are substituted at runtime using the fields selected in your rule SQL. An empty template forwards the full rule output.

10. **Fallback Actions (Optional)**: If you want to improve reliability in case of message delivery failure, you can define one or more fallback actions. These actions will be triggered if the primary Sink fails to process a message. See [Fallback Actions](../delivery.md#fallback-actions) for more details.

11. **Advanced settings (optional)**: For details, see [Delivery and Failures](../delivery.md).

12. Before clicking **Create**, you can click **Test Connectivity** to test that the Sink can be connected to the RocketMQ server.

13. Click the **Create** button to complete the Sink configuration. A new Sink will be added to the **Action Outputs.**

14. On the **Create Rule** page, verify the configured information. Click the **Save** button to generate the rule.

## Create a Rule with RocketMQ Sink for Events Recording

The rule creation steps are similar to those in [Create a Rule with RocketMQ Sink for Message Storage](#create-a-rule-with-rocketmq-sink-for-message-storage) except for the SQL rule syntax.

The SQL rule syntax for online/offline status recording is as follows:

```sql
SELECT
  *
FROM
  "$events/client_connected", "$events/client_disconnected"
```

The example uses the supported historical event-topic aliases. For new rules, you can use `$events/client/connected` and `$events/client/disconnected`. Reuse `TopicTest` for these events.

## Verify Delivery

Keep the RocketMQ consumer running before publishing. Use a consumer or RocketMQ message-query tool that displays the **message body**; the sample Java consumer's `MessageExt` summary alone does not show the payload.

On the MQTT client machine, publish:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"rocketmq-001","temperature":25.6}'
```

Consume or query the new record in `TopicTest` and confirm `rocketmq-001` in its body. If the optional event rule is enabled, separately confirm connect and disconnect event records for client ID `emqx-integration-test`; their counts differ from the single MQTT-message record.

## If the Record Does Not Arrive

Check the rule's matched and failed counters, then the Action's status and error details. No rule matches usually means the MQTT topic differs from the SQL filter. Matches without delivery call for checking the destination name, credentials, network access, and payload or schema errors. After correcting the cause, publish a **new** test ID and confirm it at rocketmq. A Connected status alone does not prove delivery.

## Clean Up

Disable the test rule first, then remove its Action and any connector used only by this test. Remove only the test records or resources you created; keep shared destinations and credentials used by other applications. Stop local test containers after verification. Cloud resources can continue to incur charges until removed.

## Delivery and Failure Behavior

Review [delivery, buffering, retries, and fallback actions](../delivery.md). A successful MQTT publish is a different checkpoint from acceptance by the destination and consumption by your application. Plan for retries, duplicates, capacity limits, and recovery at those boundaries.
