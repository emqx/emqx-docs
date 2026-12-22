---
description: "Decode an Avro MQTT payload and republish it as JSON. Then reverse the direction: publish JSON and verify that a device-side decoder receives the same record in Avro format."
---

# Convert Avro Records to and from JSON

Decode an Avro MQTT payload and republish it as JSON. Then reverse the direction: publish JSON and verify that a device-side decoder receives the same record in Avro format.

## Before You Begin

Use a test EMQX Enterprise deployment with Schema Registry, Dashboard access, MQTTX CLI, and Python 3.12. The sample uses `avro==1.11.3` and `paho-mqtt==2.1.0` with callback API version 2. It connects to a local broker at `127.0.0.1:1883` without authentication; adapt the client connection, credentials, and TLS for another deployment.

Run the Python setup on your workstation in an empty example directory:

```bash
python3 -m venv .venv
. .venv/bin/activate
python -m pip install avro==1.11.3 paho-mqtt==2.1.0
```

<a id="1-register-the-avro-schema"></a>

## Register the Avro Schema

Save this as `user.avsc`. In Dashboard, open **Smart Data Hub -> Schema Registry -> Internal -> Create**. Set **Name** to `avro_user`, **Type** to **Avro**, and paste the same schema, then create it.

```json
{
  "type": "record",
  "name": "myrecord1",
  "fields": [
    {"name": "name", "type": "string"},
    {"name": "favorite_number", "type": ["int", "null"]},
    {"name": "favorite_color", "type": ["string", "null"]}
  ]
}
```

The device and EMQX must use compatible schemas. This example uses the same record definition in both places.

<a id="2-prepare-the-client"></a>

## Prepare the Client

Save the following complete program as `avro_client.py` beside `user.avsc`. It can publish the binary test record or subscribe to `avro_out` and decode one received record.

```python
import io
import json
import os
import sys
from pathlib import Path
import avro.io
import avro.schema
import paho.mqtt.client as mqtt
import paho.mqtt.publish as publish

HOST = os.environ.get("MQTT_HOST", "127.0.0.1")
PORT = int(os.environ.get("MQTT_PORT", "1883"))
CLIENT_ID = "avro-example"
INPUT_TOPIC = "t/avro"
OUTPUT_TOPIC = "avro_out"
SAMPLE = {"name": "Shawn", "favorite_number": 666, "favorite_color": "red"}
SCHEMA = avro.schema.parse(Path("user.avsc").read_text())


def encode(data):
    buffer = io.BytesIO()
    avro.io.DatumWriter(SCHEMA).write(data, avro.io.BinaryEncoder(buffer))
    return buffer.getvalue()


def decode(data):
    return avro.io.DatumReader(SCHEMA).read(avro.io.BinaryDecoder(io.BytesIO(data)))

def on_connect(client, userdata, flags, reason_code, properties):
    if reason_code.is_failure:
        raise RuntimeError(f"Connection failed: {reason_code}")
    client.subscribe(OUTPUT_TOPIC, qos=0)


def on_subscribe(client, userdata, mid, reason_codes, properties):
    if any(code.is_failure for code in reason_codes):
        raise RuntimeError(f"Subscription failed: {reason_codes}")
    print(f"Subscribed to {OUTPUT_TOPIC}; publish the JSON input now", flush=True)


def on_message(client, userdata, message):
    decoded = decode(message.payload)
    print(message.topic, json.dumps(decoded, sort_keys=True), flush=True)
    client.disconnect()


if __name__ == "__main__":
    if len(sys.argv) != 2 or sys.argv[1] not in ("publish-binary", "receive-binary"):
        raise SystemExit("Use publish-binary or receive-binary")
    if sys.argv[1] == "publish-binary":
        publish.single(INPUT_TOPIC, payload=encode(SAMPLE), qos=1,
                       hostname=HOST, port=PORT, client_id=CLIENT_ID + "-pub")
    else:
        client = mqtt.Client(mqtt.CallbackAPIVersion.VERSION2,
                             client_id=CLIENT_ID + "-sub", protocol=mqtt.MQTTv311)
        client.on_connect = on_connect
        client.on_subscribe = on_subscribe
        client.on_message = on_message
        client.connect(HOST, PORT)
        client.loop_forever()

```

<a id="decoding-scenario"></a>

<a id="3-decode-avro-into-json"></a>

## Decode Avro Into JSON

In Dashboard, open **Integration → Rules → Create**. Set **Rule ID** to `decode_avro_user` and enter the following SQL.

```sql
SELECT
  schema_decode('avro_user', payload) AS avro_user
FROM "t/avro"
WHERE avro_user.name = 'Shawn'
```

Add **Republish** with topic `avro_user/${avro_user.name}`, payload `${avro_user}`, QoS `0`, retain `false`, and Direct Dispatch enabled. Save the rule.

In terminal A, subscribe and wait for confirmation:

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i avro-json-sub -t avro_user/Shawn
```

In terminal B, using the virtual environment and example directory, publish the binary record:

```bash
python avro_client.py publish-binary
```

Terminal A should receive this JSON on `avro_user/Shawn` (field order may differ):

```json
{"name":"Shawn","favorite_number":666,"favorite_color":"red"}
```

<a id="encoding-scenario"></a>

<a id="4-encode-json-into-avro"></a>

## Encode JSON Into Avro

Return to **Integration → Rules → Create**. Set **Rule ID** to `encode_avro_user` and enter the following SQL.

```sql
SELECT schema_encode('avro_user', json_decode(payload)) AS avro_user
FROM "avro_in"
```

The encoder takes a decoded map, so `json_decode` is required for the JSON input. Add **Republish** with topic `avro_out`, payload `${avro_user}`, QoS `0`, retain `false`, and Direct Dispatch enabled. Save the rule.

Start the binary subscriber in terminal B:

```bash
python avro_client.py receive-binary
```

Wait for `Subscribed to avro_out; publish the JSON input now`. In another terminal, publish:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -i avro-json-pub -t avro_in -m '{"name":"Shawn","favorite_number":666,"favorite_color":"red"}'
```

The Python subscriber should print `avro_out` followed by the same three record fields and then exit. This receiver-side decode verifies the binary result; a Connected status or publisher acknowledgment does not.

## If Conversion Fails

| Symptom | Check |
| --- | --- |
| Rule SQL error | Match the schema name exactly and ensure the device uses the same schema. |
| JSON decoder error | Send JSON to `avro_in`; send raw Avro bytes to `t/avro`. |
| No decoded message | Check that the subscriber was ready, the rule is enabled, and `name` is `Shawn`. |
| Device cannot decode the result | Confirm the Republish payload is `${avro_user}` and the receiver loads the same `user.avsc`. |

## Clean Up

Stop the MQTTX subscriber. In **Integration → Rules**, disable the two sample rules to keep their configuration for later use, or delete them if you are done with the example. Before deleting `avro_user`, confirm that no rules or other configurations still reference it, including any sample rules you kept. Keep the schema and client as application source if you plan to use this format. For a schema hosted outside EMQX, see [External Confluent Schema Registry](schema-registry.md#external-schema-registry).
