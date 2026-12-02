---
description: "Delegate payload encoding and decoding to an HTTP service. This example applies XOR twice and republishes the original text alongside its encoded form, so you can verify the round trip."
---

# Use a Custom HTTP Codec

Delegate payload encoding and decoding to an HTTP service. This example applies XOR twice and republishes the original text alongside its encoded form, so you can verify the round trip.

The XOR operation demonstrates the codec contract; it is not encryption. This integration differs from both an HTTP Sink and an external Confluent Schema Registry.

## Before You Begin

Use a test EMQX Enterprise deployment, Dashboard access, MQTTX CLI, and Python 3.12 with Flask 3.1.0. EMQX must be able to reach the codec endpoint.

The sample Flask service has no authentication. Run it in an isolated test environment.

<a id="1-start-the-codec-service"></a>

## Start the Codec Service

In a new workstation directory, create an environment:

```bash
python3 -m venv .venv
. .venv/bin/activate
python -m pip install Flask==3.1.0
```

Save this as `myapp.py`:

```python
import base64
from flask import Flask, request

app = Flask(__name__)


@app.route("/serde", methods=["POST", "GET"])
def serde():
    body = request.args if request.method == "GET" else request.get_json(force=True)
    payload64 = body["payload"]
    if request.method == "GET":
        payload64 += "=" * (-len(payload64) % 4)
        payload = base64.urlsafe_b64decode(payload64)
    else:
        payload = base64.b64decode(payload64)
    result = bytes(value ^ 122 for value in payload)
    # Raw Base64 bytes: do not JSON-encode this response.
    return base64.b64encode(result), 200, {"Content-Type": "text/plain"}

```

If EMQX and Flask run directly on the same host, start Flask on the loopback interface in terminal A.

```bash
flask --app myapp run --host 127.0.0.1 --port 9500
```

If EMQX runs in a container, start Flask with `--host` set to a private interface address that the EMQX container can reach. If Flask runs in a separate container on the same isolated network, use `--host 0.0.0.0` inside the Flask container and register the codec using that container's service hostname. Use the address reachable from the EMQX container when registering the codec.

Keep the process running. This development server is sufficient for the example; a deployed codec needs its own service and availability management.

<a id="2-register-the-http-codec"></a>

## Register the HTTP Codec

Open **Smart Data Hub -> Schema Registry -> Internal -> Create**:

| Field | Value |
| --- | --- |
| Name | `myhttp` |
| Type | **External HTTP** |
| URL | `http://127.0.0.1:9500/serde` when EMQX and the service run directly on the same host; otherwise use the EMQX-reachable endpoint. |
| Method | **POST** |

Create the schema. Keep POST for this example; the contract also supports GET, described below.

<a id="3-call-the-codec-from-a-rule"></a>

## Call the Codec from a Rule

In Dashboard, open **Integration → Rules → Create**. Set **Rule ID** to `http_codec_roundtrip` and enter the following SQL.

```sql
SELECT
  schema_encode('myhttp', payload) AS encoded,
  schema_decode('myhttp', encoded) AS decoded
FROM "t/external_http"
```

The rule calls the service twice: once to encode the input, then once to decode that result. Add **Republish** with topic `external_http/out`, payload `${.}`, QoS `0`, retain `false`, and Direct Dispatch enabled. Save the rule.

<a id="4-verify-the-round-trip"></a>

## Verify the Round Trip

In terminal B, subscribe and wait for confirmation:

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i http-codec-sub -t external_http/out
```

In terminal C, publish:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -i http-codec-pub -t t/external_http -m hello
```

The subscriber should receive this result on `external_http/out`:

```json
{"encoded":"\u0012\u001f\u0016\u0016\u0015","decoded":"hello"}
```

Compare both fields with the expected output. The `encoded` field shows the XOR result, and `decoded` should restore the original text `hello`. Sequences such as `\u0012` are JSON escapes for control characters in the XOR result. The codec HTTP response carries those bytes as Base64. If the rule fails, check its recorded error and the HTTP service's request logs.

## External HTTP API Specification

The service exposes one endpoint for both `schema_encode` and `schema_decode`.

| Field | Meaning |
| --- | --- |
| `payload` | Base64 representation of the value passed to the function. |
| `type` | `encode` or `decode`. |
| `schema_name` | Name of the External HTTP schema in EMQX. |
| `opts` | Configured options string, passed unchanged. |

**POST** is the default. It sends a JSON body; `payload` uses standard Base64. **GET** sends these fields as query parameters, with URL-safe Base64 **without padding** for `payload`. Existing URL query parameters are retained and the codec fields appended.

A successful response must use HTTP status **200** and contain the Base64 result directly in the response body. Do not add JSON quotes or wrap the string in a JSON object.

## Configuration Reference

| Field | Required | Purpose |
| --- | --- | --- |
| Name | Yes | Unique schema identifier used in rule functions. |
| Type | Yes | **External HTTP**. |
| URL | Yes | Complete service endpoint. |
| Method | Yes | **POST** by default; **GET** when the service expects query parameters. |
| Params | No | Options string sent as `opts`. |
| Headers | No | Request headers; `content-type: application/json` is supplied by default. Add service authentication headers as needed. |
| Enable TLS | No | Enable for a TLS endpoint; see [TLS for external resources](../../../guides/network/overview.md#tls-for-external-resource-access). |

## Diagnose and Clean Up

| Symptom | Check |
| --- | --- |
| Connection failure | Resolve and reach the codec URL from the EMQX node, accounting for container boundaries. |
| Decode error at the service | Match the POST/GET Base64 rules; GET omits padding. |
| EMQX rejects the response | Return HTTP 200 and raw Base64, not a JSON-wrapped string. |
| No MQTT result | Confirm the subscriber was ready, the rule input topic matches, and the Republish action uses `${.}`. |

Stop the subscriber. In **Integration → Rules**, disable `http_codec_roundtrip` to keep its configuration, or delete it when you are done with the example. Before deleting `myhttp`, confirm that no rules or transformations still reference it, including any sample rule you kept. If no other active configuration needs the sample codec service, stop Flask with **Ctrl+C**. An unavailable external codec can fail message processing that depends on it; review failure behavior before using it in a production pipeline.
