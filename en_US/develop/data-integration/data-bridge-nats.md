# Send MQTT Messages to NATS

You can use a NATS Sink to publish rule results to an external NATS server. This example forwards the payload of each MQTT message on `sensor/+/data` to the NATS subject `emqx.events`.

If you want NATS clients to connect directly to EMQX and exchange messages with MQTT clients, use the [NATS Gateway](../gateway/nats.md). You do not need to enable the gateway to use the Sink.

## Before You Begin

- Use an EMQX Dashboard account with permission to create connectors, rules, and actions.
- Install the [NATS CLI](https://github.com/nats-io/natscli) and [MQTTX CLI](https://mqttx.app/cli). The example uses Docker to run a local NATS server and assumes EMQX runs on the host with an MQTT listener at `127.0.0.1:1883`.
- If you use an existing NATS service, make sure every EMQX node can reach it. The NATS account used by the connector must be able to publish to the target subject and subscribe to the client’s reply inbox subjects (`_INBOX.enats.>`). Adjust the addresses, credentials, and TLS settings in the example. In a container, `127.0.0.1` refers to the container itself.

## Prepare NATS

Choose a delivery mode based on your message storage and acknowledgment requirements.

| Mode | When to use it | How EMQX confirms publication |
| --- | --- | --- |
| Core NATS (`core`, default) | Deliver live events to active subscribers. Supports batching. | EMQX waits for the server to process pending commands once per batch (flush). This does not confirm storage or consumption. |
| JetStream (`jetstream`) | Store events in a stream for later consumption or replay. | EMQX waits for a publish acknowledgment (PubAck) from the stream for each message. Set `resource_opts.batch_size` to `1`. |

Start a test server with JetStream enabled. Both modes work on this server. To avoid conflicts with a local NATS gateway on port `4222`, the example uses host port `14222`.

```bash
docker run --rm -d --name emqx-nats-test -p 127.0.0.1:14222:4222 nats:2.10 -js
```

For **JetStream** only, create a stream that captures the target subject. If you use an existing stream, check that its subject filter matches `emqx.events`.

```bash
nats --server nats://127.0.0.1:14222 stream add EMQX_TEST --subjects emqx.events --storage file --defaults
```

## Create a Connector

1. In the Dashboard, go to **Integration** -> **Connectors** and click **Create**.
2. Select **NATS**, click **Next**, and name the connector `my_nats`.
3. Configure the connection to the test server.

   | Setting | Example and usage |
   | --- | --- |
   | Servers (`servers`) | Enter `127.0.0.1:14222`. The default port is `4222`. For failover, separate addresses with commas. Each pooled connection tries the servers in the order listed until it connects. The server list provides failover only and does not balance load across servers. |
   | Pool size (`pool_size`) | The number of NATS client connections in the pool. The default is `8`. Increase it if multiple actions share the connector and need to publish more messages concurrently. |
   | Connect timeout (`connect_timeout`) | The maximum time to connect to a server, including the protocol handshake and authentication. The default is `5s`. |
   | Authentication (`authentication`) | Use `none` for this test. Other options are username and password (`user_password`), `token`, `nkey` (user NKey seed), and `jwt` (the full contents of a NATS `.creds` file). |
   | TLS (`ssl.enable`) | TLS is enabled by default. Disable it for this local plaintext server. For TLS connections, the default `starttls` handshake upgrades the connection after the NATS `INFO` frame. Select `first` only if the server supports TLS-first. |

4. Click **Test Connectivity**. If the test succeeds, click **Create** and check that the connector status is **Connected**.

## Create a Rule with a NATS Sink

1. Go to **Integration** -> **Rules**, click **Create**, and enter `forward_to_nats` as the rule ID.
2. Enter the following SQL to select the message payload and the original MQTT topic.

   ```sql
   SELECT payload, topic
   FROM "sensor/+/data"
   ```

3. Click **Add Action**, select **NATS**, and create a Sink named `nats_events`. Select the `my_nats` connector.
4. Configure the publishing parameters. Include every field referenced by a template in the rule's `SELECT` clause.

   | Parameter | Value |
   | --- | --- |
   | Subject (`subject`) | Enter `emqx.events`. If you use a template, it must render to a valid NATS publish subject. |
   | Payload template (`payload_template`) | Keep `${.payload}` to forward the MQTT payload. Use `${.}` to serialize the entire rule result instead. |
   | Headers (`headers`) | Optional. To include the original MQTT topic, add a header with key `x-topic` and value `${.topic}`. Both support templates. The server must support headers. |
   | Delivery mode (`delivery_mode`) | Select `core` or `jetstream`. For JetStream, keep the batch size (`resource_opts.batch_size`) at `1`. |
   | Message ID template (`msg_id_template`) | Leave blank for this test. Only JetStream uses this field for duplicate detection. |

5. Click **Create** to add the Sink. Confirm that `nats_events` appears in the rule's action outputs, then click **Create** to save the rule.

## Verify Delivery

1. For Core NATS, start a subscriber **before** publishing. Wait until the CLI reports that it has subscribed. For JetStream, skip to step 2.

   ```bash
   nats --server nats://127.0.0.1:14222 sub emqx.events --count 1
   ```

2. In another terminal, publish a test message to EMQX.

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -t 'sensor/1/data' -m '{"test_id":"nats-001","temperature":25.6}'
   ```

3. Check the result for your delivery mode.

   - **Core NATS**: The subscriber should print the payload containing `nats-001` and exit.
   - **JetStream**: Run the following commands to check the message count and read the first message in the new stream. Expect one message on `emqx.events` with `nats-001` in the payload.

     ```bash
     nats --server nats://127.0.0.1:14222 stream info EMQX_TEST
     nats --server nats://127.0.0.1:14222 stream get EMQX_TEST 1
     ```

     If you use an existing stream or repeat the test, publish a message with a new test ID. In the commands above, use your stream name and replace `1` with the new message’s stream sequence number. Check that the payload contains the new test ID.

## Troubleshoot Missing Messages

- **The rule did not match.** Check the rule metrics and confirm that the MQTT topic matches `sensor/+/data`.
- **The rule matched but the action failed.** Check the [Sink status and statistics](./data-bridges.md#sink-status-and-statistics), connector address, TLS settings, and publish permissions. Check that the rule output contains all fields referenced by the subject, payload, header, and message ID templates. Verify that the rendered subject is valid. For JetStream, check that a stream covers the subject and returns a PubAck.
- **The action succeeded but the Core NATS subscriber received nothing.** Check that the subscriber connected to the same server and subscribed to the correct subject before publication. Publish again with a new test ID.

## Clean Up

Disable and delete the test rule, then remove the test Sink and connector if no other rules or actions use them. Stop the disposable container when you no longer need its stream data.

```bash
docker stop emqx-nats-test
```

## Delivery and Failure Handling

An MQTT acknowledgment confirms receipt by EMQX. Check the Sink and the destination separately to verify publication and consumption. Each publish attempt has a timeout of 5 seconds or the request TTL, whichever is shorter. If the attempt times out, NATS may already have received the message. Retrying can produce duplicates.

EMQX can retry transient failures, such as connection interruptions, publish timeouts, and temporary JetStream unavailability. EMQX does not retry messages that fail template rendering. Check the rule output and correct the rule or Sink templates before publishing again.

To enable JetStream deduplication, set `msg_id_template` to a unique event ID that stays the same across retries. For example, if the rule returns an `event_id` field, use `${.event_id}`. EMQX sends the result as `Nats-Msg-Id`. The stream stores only one copy of messages with the same ID within its [deduplication window](https://docs.nats.io/reference/jetstream/api/headers/). If the template is empty, EMQX omits this header. Core NATS ignores this setting.

To handle messages that the Sink fails to deliver, configure [fallback actions](./data-bridges.md#fallback-actions).
