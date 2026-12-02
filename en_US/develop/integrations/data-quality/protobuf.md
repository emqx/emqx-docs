---
description: "Decode a Protobuf Person message and route it by name. Then encode JSON into the same Protobuf message type and verify the binary output in a subscriber."
---

# Convert Protobuf Messages to and from JSON

Decode a Protobuf `Person` message and route it by name. Then encode JSON into the same Protobuf message type and verify the binary output in a subscriber.

## Before You Begin

Use a test EMQX Enterprise deployment, Dashboard access to Schema Registry and Rules, MQTTX CLI, and Python 3.12. The example uses `protobuf==4.25.3`, `grpcio-tools==1.62.2`, and `paho-mqtt==2.1.0` with callback API version 2.

The clients use a local broker at `127.0.0.1:1883` without authentication. Adapt the connection, credentials, and TLS for your deployment. In an empty workstation directory, create a virtual environment:

```bash
python3 -m venv .venv
. .venv/bin/activate
python -m pip install protobuf==4.25.3 grpcio-tools==1.62.2 paho-mqtt==2.1.0
```

<a id="1-register-and-compile-the-message-definition"></a>

## Register and Compile the Message Definition

Save this as `person.proto`:

```protobuf
syntax = "proto2";
message Person {
  required string name = 1;
  required int32 id = 2;
  optional string email = 3;
}
```

In Dashboard, open **Smart Data Hub -> Schema Registry -> Internal -> Create**. Set **Name** to `protobuf_person`, **Type** to **Protobuf**, and **Creation Method** to **Input**. Paste the same definition and create the schema.

For a multi-file schema, choose **Upload Protobuf Bundle**, upload the `.tar.gz`, and specify **Root Proto File**. The entry file must be at the root of the bundle. This example uses a single input file.

Compile the device-side Python module in the example directory:

```bash
python -m grpc_tools.protoc -I. --python_out=. person.proto
```

This creates `person_pb2.py`. The message type passed to the EMQX codec functions must match the definition's `Person` name.

<a id="2-prepare-the-client"></a>

## Prepare the Client

Save this complete program as `protobuf_client.py` beside `person_pb2.py`:

```python
import json
import os
import sys
import person_pb2
import paho.mqtt.client as mqtt
import paho.mqtt.publish as publish

HOST = os.environ.get("MQTT_HOST", "127.0.0.1")
PORT = int(os.environ.get("MQTT_PORT", "1883"))
CLIENT_ID = "protobuf-example"
INPUT_TOPIC = "t/protobuf"
OUTPUT_TOPIC = "protobuf_out"
SAMPLE = {"name": "Shawn", "id": 1, "email": "shawn@example.com"}


def encode(data):
    return person_pb2.Person(**data).SerializeToString()


def decode(data):
    person = person_pb2.Person()
    person.ParseFromString(data)
    return {"name": person.name, "id": person.id, "email": person.email}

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

<a id="3-decode-protobuf-into-json"></a>

## Decode Protobuf Into JSON

In Dashboard, open **Integration → Rules → Create**. Set **Rule ID** to `decode_protobuf_person` and enter the following SQL.

```sql
SELECT
  schema_decode('protobuf_person', payload, 'Person') AS person
FROM "t/protobuf"
WHERE person.name = 'Shawn'
```

Add **Republish** with topic `person/${person.name}`, payload `${person}`, QoS `0`, retain `false`, and Direct Dispatch enabled. Save the rule.

In terminal A, subscribe and wait for confirmation:

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i protobuf-json-sub -t person/Shawn
```

In terminal B, activate the environment and run:

```bash
python protobuf_client.py publish-binary
```

The subscriber should receive:

```json
{"name":"Shawn","id":1,"email":"shawn@example.com"}
```

<a id="encoding-scenario"></a>

<a id="4-encode-json-into-protobuf"></a>

## Encode JSON Into Protobuf

Return to **Integration → Rules → Create**. Set **Rule ID** to `encode_protobuf_person` and enter the following SQL.

```sql
SELECT
  schema_encode('protobuf_person', json_decode(payload), 'Person') AS protobuf_person
FROM "protobuf_in"
```

Add **Republish** with topic `protobuf_out`, payload `${protobuf_person}`, QoS `0`, retain `false`, and Direct Dispatch enabled. Save the rule.

Start the binary subscriber before sending the input:

```bash
python protobuf_client.py receive-binary
```

Wait for `Subscribed to protobuf_out; publish the JSON input now`. In another terminal, publish:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -i protobuf-json-pub -t protobuf_in -m '{"name":"Shawn","id":1,"email":"shawn@example.com"}'
```

The Python client should print `protobuf_out` and the same `name`, `id`, and `email`, then exit. Its successful decode checks the receiving side of the conversion.

## Diagnose and Clean Up

If the rule fails, check the schema name, `Person` message type, and required fields. Send Protobuf bytes to `t/protobuf` and JSON to `protobuf_in`. If no result arrives, check enabled rules, subscription timing, topic authorization, and the `name = 'Shawn'` filter.

Stop the MQTTX subscriber. In **Integration → Rules**, disable the two sample rules to keep their configuration for later use, or delete them if you are done with the example. Before deleting `protobuf_person`, confirm that no rules or other configurations still reference it, including any sample rules you kept. Keep `.proto` and generated client files together when maintaining an application.
