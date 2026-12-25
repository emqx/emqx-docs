---
description: "Send MQTT payloads to an HTTP endpoint with an EMQX Connector, Sink, and rule, then verify the received requests."
---

# Send MQTT Messages to an HTTP Endpoint

Create a rule that posts MQTT payloads to an HTTP service. Verify delivery by finding the message's event ID in the receiving service.

**Tested environment:** EMQX Enterprise 6.3.1, MQTTX CLI 1.13.0, and Python 3.13.7 on a macOS ARM64 Docker host. The Connector, Sink, and rule were created in Dashboard, and two distinct messages were received at the HTTP endpoint.

For simple message/event forwarding without custom rule SQL, use the [Webhook workflow](webhook.md).

## Before You Begin

You need Docker running Linux containers, [MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation), and EMQX Dashboard access. Check the client installation with `mqttx --version`. This tutorial uses JSON payloads and a disposable HTTP receiver. For a real service, use its reachable URL, authentication requirements, and HTTPS settings.

The shared test environment uses a Docker network named `emqx-integration-network` and an EMQX container named `emqx-integration` for data integration tests. If the network already exists and the EMQX container is running on it, reuse them and continue to [Start a Receiving Service](#start-a-receiving-service). Otherwise, follow the steps below to set up the shared test environment.

If you are continuing from [Quick Start](../../get-started/quick-start.md) with `emqx-quickstart` still running, stop it first to free ports `1883` and `18083`:

```bash
docker stop emqx-quickstart
```

Stopping preserves its data and the authentication settings from the MQTT lessons. This tutorial uses a separate broker with its own configuration. You can restart Quick Start after you finish using the shared test environment. If another service uses these ports, resolve that conflict before continuing.

On your computer, create the shared Docker network only if it does not already exist:

```bash
docker network create emqx-integration-network
```

If you previously created the `emqx-integration` container on this network and it is stopped, start it without creating a new container:

```bash
docker start emqx-integration
```

If the container does not exist, create it on the shared network:

```bash
docker run -d --name emqx-integration --network emqx-integration-network --hostname docs-di.emqx.local -e EMQX_NODE_NAME=emqx@docs-di.emqx.local -e EMQX_SECURITY_PROFILE=legacy -p 127.0.0.1:1883:1883 -p 127.0.0.1:18083:18083 emqx/emqx-enterprise:6.3.1
```

Check that EMQX is running:

```bash
docker exec emqx-integration emqx ctl status
```

Wait for **is started**. Open [Dashboard](http://127.0.0.1:18083); on a fresh instance, sign in with `admin` / `public` and change the password when prompted. The `legacy` profile accepts anonymous MQTT connections; this test environment is for local evaluation only.

<a id="1-start-a-receiving-service"></a>

## Start a Receiving Service

Save the following as `http_receiver.py` in a new directory on your computer:

```python
import json
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer


class Receiver(BaseHTTPRequestHandler):
    def do_POST(self):
        body = self.rfile.read(int(self.headers.get("Content-Length", "0")))
        try:
            message = json.loads(body)
        except (UnicodeDecodeError, json.JSONDecodeError):
            self.send_error(400, "Expected JSON")
            return
        print(json.dumps({"path": self.path, "body": message}), flush=True)
        self.send_response(200)
        self.send_header("Content-Type", "application/json")
        self.end_headers()
        self.wfile.write(b'{"received":true}')


ThreadingHTTPServer(("0.0.0.0", 8080), Receiver).serve_forever()
```

From that directory, start the receiver. No third-party Python packages are needed:

```bash
docker run -d --name docs-di-http --network emqx-integration-network --network-alias http-receiver -v "$PWD/http_receiver.py:/app/http_receiver.py:ro" python:3.13.7-alpine python /app/http_receiver.py
```

The server listens inside its container. Its port is not published to your host; EMQX reaches it through the shared Docker network. This receiver prints requests for verification and is not a production application server.

<a id="2-create-the-http-connector"></a>

## Create the HTTP Connector

1. Open **Integration -> Connectors**. On an empty Connector list, select the **HTTP Server** card. If Connectors already exist, select **Create -> HTTP Server -> Next**. Configure:

   | Setting | Value |
   | --- | --- |
   | Connector Name | `docs_http` |
   | URL | `http://http-receiver:8080` |
   | Header | `content-type: application/json` |
   | OAuth2 Client Credentials | Off for this test environment |
   | Enable TLS | Off for this test environment |

2. Select **Test Connectivity** and confirm it succeeds, then select **Create**. In the **Created Successfully** dialog, select **Back to Connector List**. Confirm `docs_http` is connected before continuing.

In another deployment, replace the URL with an address reachable from each EMQX node. `localhost` in the Connector URL refers to the EMQX node or container, not your computer or another container.

<a id="3-create-the-rule-and-sink"></a>

## Create the Rule and Sink

1. Open **Integration -> Rules -> Create**. Set **ID** to `docs_http_rule` and replace the SQL with:

   ```sql
   SELECT payload
   FROM "docs/http"
   ```

2. Select **Add Action**. Set **Type of Action** to **HTTP Server** and leave **Action** at **Create Action**. Configure the new Sink:

   | Setting | Value |
   | --- | --- |
   | Name | `docs_http_sink` |
   | Connectors | `docs_http` |
   | URL Path | `/messages` |
   | Method | `POST` |
   | Body | `${payload}` |
   | Header | `content-type: application/json` |

3. Select **Create** in the Action form. The form closes and adds `docs_http_sink` to **Action Outputs**. Confirm it is listed, then select **Save** on the main rule page.

   The final URL is `http://http-receiver:8080/messages`. `${payload}` sends the selected MQTT payload as the request body; this receiver requires that payload to be valid JSON.

<a id="4-publish-and-verify-receipt"></a>

## Publish and Verify Receipt

1. Run on your computer:

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-integration-pub -t docs/http -m '{"event_id":"http-001","temperature":21.5}'
   docker logs docs-di-http
   ```

   Look for a received request with the matching path and event ID:

   ```json
   {"path":"/messages","body":{"event_id":"http-001","temperature":21.5}}
   ```

2. Publish a second payload to distinguish a new receipt from earlier logs:

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-integration-pub -t docs/http -m '{"event_id":"http-002","temperature":21.5}'
   docker logs docs-di-http
   ```

   Find a new `/messages` request containing `http-002` and `21.5`. Allow a few seconds for asynchronous delivery and repeat the log command if needed. In Dashboard, open `docs_http_rule` to inspect its matched and successful action counts. These counters are intermediate checkpoints; the receiver's matching request confirms this flow. In this test environment, HTTP `200` means the receiver parsed and printed the JSON, not that another business system committed it.

## If the Request Does Not Arrive

Starting in EMQX 6.3.3, HTTP 502 and 504 responses and temporary DNS resolution failures are recoverable and can be retried by the Action buffer. In asynchronous query mode, the buffer controls retries for recoverable HTTP responses using `resume_interval` and `request_ttl`. With OAuth2 client credentials, an HTTP 401 triggers a token refresh and one retry without resetting the configured HTTP retry budget.

| Symptom | Check |
| --- | --- |
| Connector disconnected | Receiver container, DNS/network reachability, URL, port, authentication, and TLS. |
| Connected but no request | Rule enabled state and exact topic `docs/http`; then Sink binding and its failed/queued counters. |
| HTTP 400 from this receiver | MQTT payload must be JSON. Use `${payload}` without wrapping it in another quoted string. |
| HTTP 401/403 from a real service | Required headers/token scopes and whether the target accepts the configured authentication method. |
| Duplicate requests or timeout | Check target latency, request TTL, and retry behavior. Use an application event ID if the target must deduplicate. |

## Build Requests from Rule Results

Set the scheme, host, and port in the Connector URL. For each rule result, EMQX renders placeholders in the URL path and joins the Connector's path with the Sink's **URL Path**. It also renders header names and values and the Sink's **Body**. An action header overrides a Connector header with the same name.

For example, to forward messages to a service that routes requests by client ID, select the template fields in the rule:

```sql
SELECT clientid, qos, timestamp,
       json_encode(clientid) AS clientid_json,
       json_encode(topic) AS topic_json,
       json_encode(payload) AS payload_json
FROM "t/#"
```

Use these settings for that service:

| Sink field | Example |
| --- | --- |
| URL Path | `/devices/${clientid}/messages` |
| Headers | `content-type: application/json` and `x-mqtt-client: ${clientid}` |
| Body | The JSON template below |

```json
{
  "topic": ${topic_json},
  "payload": ${payload_json},
  "clientid": ${clientid_json},
  "qos": ${qos},
  "timestamp": ${timestamp}
}
```

This example includes the MQTT payload as a JSON string. Use a client ID that is safe in a URL path. The rule pre-encodes string values for the JSON body. Keep the fixed path and body from the earlier example when testing with its local receiver.

## Secure Requests with OAuth2

HTTP Connectors support OAuth2 Client Credentials from EMQX 6.0.4. EMQX obtains and refreshes a token, then adds `Authorization: Bearer <access_token>` to target requests.

In the Connector, turn on **OAuth2 Client Credentials**:

| Setting | Contract |
| --- | --- |
| Token Endpoint | Required HTTP(S) token URL, without user information. Use HTTPS for credentials in transit. |
| Client ID / Client Secret | Credentials issued for EMQX by the authorization server. |
| Scope | Optional scope requested from that server. |
| Token Request Timeout | Token-request timeout; documented default is 5 seconds. |
| Enable TLS | TLS configuration for the token endpoint, separate from the target HTTP server's TLS configuration. |

EMQX sends an HTTP `POST` to the token endpoint with the `application/x-www-form-urlencoded` content type. The endpoint must accept `grant_type=client_credentials`, `client_id`, `client_secret`, and optional `scope` as form fields. It must return HTTP `200` with JSON containing `access_token`; if included, `token_type` must be `Bearer` and `expires_in` must be a positive integer. Client authentication using an HTTP Basic header at the token endpoint is not supported by this flow.

Do not add an `Authorization` header to the Connector or Sink when OAuth2 is enabled: it conflicts with EMQX's generated header. Failure to obtain a token makes the Connector health check report `disconnected`.

For configuration-file deployments, add the following `oauth2` block inside the HTTP Connector, alongside `url`, `headers`, and `ssl`. Replace the token URL and client credentials with the values issued for your deployment. The nested `ssl` block applies to the token endpoint.

```hocon
oauth2 {
    enable = true
    grant_type = client_credentials
    token_endpoint = "https://auth.example.com/oauth/token"
    client_id = "emqx-client"
    client_secret = "emqx-client-secret"
    scope = "messages.write"
    timeout = 5s
    ssl {
        enable = true
    }
}
```

## Clean Up

Remove only resources you created. If you used this page only to prepare the shared test environment, skip the HTTP-specific steps below.

Delete `docs_http_rule`, then `docs_http_sink`, then the now-unused `docs_http` Connector in Dashboard. Stop and remove this tutorial's receiver:

```bash
docker stop docs-di-http
docker rm docs-di-http
```

Keep `emqx-integration` and `emqx-integration-network` if continuing with [PostgreSQL](data-bridge-pgsql.md) or [Kafka](data-bridge-kafka.md). When all integration tutorials are finished, remove their destination containers using each tutorial's cleanup steps, then remove the shared test environment. The following commands delete the test broker's data:

```bash
docker stop emqx-integration
docker rm -v emqx-integration
docker network rm emqx-integration-network
```

If you stopped Quick Start earlier, resume it after the test environment releases ports `1883` and `18083`:

```bash
docker start emqx-quickstart
```

You can also remove the `http_receiver.py` file you created for this tutorial when you no longer need it.

## Next Steps

- [Store messages in PostgreSQL](data-bridge-pgsql.md), then [send messages to Kafka](data-bridge-kafka.md) and [receive Kafka messages in MQTT](data-bridge-kafka-receive.md). Reuse the shared test environment between tutorials.
- [Choose another integration](data-bridges.md).
- [Filter and transform rule output](rule-get-started.md).
- [Understand retries, buffering, and fallback actions](delivery.md).
- [Forward events with Webhooks](webhook.md).
