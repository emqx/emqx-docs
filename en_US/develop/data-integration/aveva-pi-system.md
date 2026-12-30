# Send MQTT Data to AVEVA PI System

Use an HTTP Server Sink to send MQTT telemetry to PI Web API as Open Message Format (OMF) data. A rule extracts the measurement and formats its timestamp. PI Web API writes the value to PI Data Archive.

If you already use a PI Connector for MQTT to collect Sparkplug data, see [Connect PI Connector for MQTT to EMQX](../connect-emqx/aveva-pi-system.md).

## Before You Begin

- Prepare a PI Web API instance with OMF Services enabled and configured for the target AF database and PI Data Archive. This example uses OMF 1.2 and Basic authentication over HTTPS. Confirm both are enabled for your deployment.
- Use a PI Web API account with permission to register OMF types and containers and write values. In production, grant the account used by the Sink only the permissions it needs for ongoing writes.
- Confirm all EMQX nodes can reach PI Web API and trust its TLS certificate.
- Prepare an MQTT client such as MQTTX CLI and permission to publish to `sensors/pi`.

## Register the OMF Type and Container

Send a Type message to define a numeric measurement with a timestamp, then send a Container message to register the destination for that measurement. Register them once before sending Data messages. Replace the example host and username. Curl prompts for the account password. If PI Web API uses a private CA, add `--cacert /path/to/ca.pem` to the curl command.

```bash
PI_OMF_URL='https://pi-web-api.example.com/piwebapi/omf'
PI_USER='pi-writer'

send_omf() {
  curl --fail-with-body --user "$PI_USER" --request POST "$PI_OMF_URL" \
    --header 'Content-Type: application/json' \
    --header 'X-Requested-With: XMLHttpRequest' \
    --header 'omfversion: 1.2' \
    --header 'action: create' \
    --header 'messageformat: json' \
    --header "messagetype: $1" \
    --data "$2"
}

send_omf type '[{"id":"emqx-sensor-type","classification":"dynamic","type":"object","properties":{"timestamp":{"type":"string","format":"date-time","isindex":true},"value":{"type":"number"}}}]'
send_omf container '[{"id":"sensor-001-temperature","typeid":"emqx-sensor-type"}]'
```

Before continuing, check the HTTP status and response body for each request. If PI Web API reports an OMF processing error, resolve it before sending Data messages. In PI System Explorer, confirm that the type and the destination for `sensor-001-temperature` were created. See [AVEVA's OMF Type example](https://docs.aveva.com/bundle/omf-with-pi-web-api/page/1017370.html) and [OMF event responses](https://docs.aveva.com/bundle/omf-with-pi-web-api/page/1016901.html).

## Create the HTTP Connector

1. In the EMQX Dashboard, go to **Integration** -> **Connectors**, click **Create**, and select **HTTP Server**.
2. Name the connector `aveva_pi_connector`. Set **URL** to the PI Web API base address, such as `https://pi-web-api.example.com`.
3. Enable TLS and configure the trusted CA if needed. Under **Headers**, add `Authorization` with the value `Basic <base64-encoded-credentials>`, where the encoded value is the PI Web API account's `username:password`.
4. Click **Test Connectivity**. When the test succeeds, click **Create**. In the **Created Successfully** dialog, click **Back to Connector List** and confirm that the connector is **Connected**.

## Create the Rule and Sink

1. Go to **Integration** -> **Rules** and create a rule with the following SQL. It converts EMQX's millisecond timestamp to a UTC date-time string and limits the example to the registered container.

   ```sql
   SELECT
     payload.sensor_id AS container_id,
     payload.value AS value,
     format_date('millisecond', 'Z', '%Y-%m-%dT%H:%M:%S.%3N%:z', timestamp) AS observed_at
   FROM "sensors/pi"
   WHERE payload.sensor_id = 'sensor-001-temperature' AND is_num(payload.value)
   ```

2. Add an **HTTP Server** action and select `aveva_pi_connector`. Set **Method** to `POST` and **URL Path** to `/piwebapi/omf`.
3. Set the request headers.

   | Header | Value |
   | --- | --- |
   | `Content-Type` | `application/json` |
   | `X-Requested-With` | `XMLHttpRequest` |
   | `omfversion` | `1.2` |
   | `action` | `create` |
   | `messageformat` | `json` |
   | `messagetype` | `data` |

4. Set **Body** to the following template, then create the Sink and save the rule.

   ```json
   [{"containerid":"${container_id}","values":[{"timestamp":"${observed_at}","value":${value}}]}]
   ```

## Publish and Verify

Publish a sample message. Adjust the broker address, port, TLS, and authentication options for your deployment.

```bash
mqttx pub -h localhost -p 1883 -t sensors/pi \
  -m '{"sensor_id":"sensor-001-temperature","value":23.5}'
```

In PI System Explorer, PI Vision, or PI DataLink, confirm that the PI point associated with `sensor-001-temperature` has a new value of `23.5` with the expected UTC timestamp. If the value is missing, check the rule and Sink statistics, the OMF response, and the container ID registered in PI Web API.

## Adapt the Integration

- To route additional sensors, register their containers and adjust the rule to select the corresponding container IDs and numeric values. For multiple readings per message, use separate rules or build a Data message containing multiple entries.
- For measurement time from the device, use a validated ISO 8601 timestamp from the payload in place of the broker timestamp.
- See [HTTP request templates](data-bridge-webhook.md#build-requests-from-rule-results) for request construction and [Delivery and failure handling](delivery.md) for retries, buffering, and fallback actions.
