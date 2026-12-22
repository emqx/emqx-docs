---
description: "Send MQTT messages and client events to an HTTP endpoint without writing rule SQL. Use an HTTP Sink when you need explicit filtering, transformation, or a custom request body."
---

# Forward Messages and Events with a Webhook

Send MQTT messages and client events to an HTTP endpoint without writing rule SQL. Use an [HTTP Sink](data-bridge-webhook.md) when you need explicit filtering, transformation, or a custom request body.

## Before You Begin

- An EMQX instance with Dashboard access.
- An HTTP endpoint reachable from EMQX that accepts JSON `POST` requests. For a disposable receiver, follow [Start a receiving service](data-bridge-webhook.md#1-start-a-receiving-service).
- MQTTX CLI or another MQTT client connected to that EMQX instance.

The example below uses the isolated Docker lab from the HTTP tutorial. Its endpoint is `http://http-receiver:8080/events`; MQTT clients on the host use `127.0.0.1:1883`. For another deployment, replace both addresses. `localhost` in a Webhook URL refers to the EMQX node, not a separate receiver.

<a id="1-create-a-webhook"></a>

## Create a Webhook

In Dashboard, open **Integration -> Webhooks -> Create Webhook**:

1. Set **Name** to `docs_webhook`.
2. Set **Method** to `POST` and **URL** to `http://http-receiver:8080/events`.
3. Select **All Messages and Events** for this isolated test. In a real deployment, select only the message/event types you need and set message topic filters to limit traffic.
4. Add required query parameters or headers for your endpoint. The disposable receiver needs neither authentication nor custom query parameters.
5. Select **Test** next to the URL to check connectivity, then **Save**.

This workflow configures event forwarding. A successful connectivity test alone does not prove that the intended event reached the endpoint.

<a id="2-trigger-and-verify-an-event"></a>

## Trigger and Verify an Event

Run on your computer:

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-webhook-pub -t docs/webhook -m '{"event_id":"webhook-001"}'
docker logs docs-di-http
```

Find a request at `/events` whose body contains:

- `event`: `message.publish`
- `clientid`: `docs-webhook-pub`
- `topic`: `docs/webhook`
- `payload`: the MQTT payload containing `webhook-001`

The forwarded event's `payload` field can be a JSON **string** containing the original MQTT payload, rather than a nested object. Decode it at the receiver if needed. Other selected client or message events can produce additional requests; their number depends on the client activity and subscriptions. Confirm the named event and event ID rather than counting all requests.

## Select Which Events to Forward

| Event group | Examples | Selection consideration |
| --- | --- | --- |
| Message lifecycle | Published, delivered, acknowledged, forwarded/dropped, delivery dropped | Use message topic filters. These events describe different points in MQTT delivery. |
| Client connection | Connected, disconnected, connection acknowledgement | A publish command can also connect and disconnect its client. |
| Authorization | Authorization result | An authorization result is distinct from a connection event. |
| Session | Subscription and unsubscription completion | Trigger with a client that subscribes or unsubscribes. |

Use the [event and field reference](rule-sql-events-and-fields.md) for the selected event's schema. Do not assume that every event has `topic`, `payload`, or the same timestamp fields.

## Authenticate the HTTP Request

From EMQX 6.0.4, Webhooks support OAuth2 Client Credentials. Obtain the token URL, client credentials, and permitted scope from the target service or authorization server, then enable **OAuth2 Client Credentials** in the Webhook.

The [HTTP OAuth2 contract](data-bridge-webhook.md#secure-requests-with-oauth2) also explains the token request/response, timeout, and TLS settings used here. For multiple scopes, use the authorization server's space-separated scope string. Do not configure a separate `Authorization` header while OAuth2 is enabled. Token-endpoint authentication must accept credentials as form fields; HTTP Basic client authentication is not supported by this flow.

Configure TLS for the target endpoint and, independently, for its token endpoint. Keep secrets in the appropriate credential fields rather than URLs or payload templates.

## Troubleshoot

| Symptom | Next check |
| --- | --- |
| Connectivity test fails | Address as seen from EMQX, DNS, port, network access, TLS, and credentials. |
| Test passes, expected event missing | Webhook enabled state, selected event types, topic filters, and which EMQX instance the client uses. |
| More requests than expected | Inspect each request's `event`; narrow the selection instead of assuming duplicate delivery. |
| Target rejects or processes a request twice | Inspect target status/body and [delivery boundaries](delivery.md); use a business event ID where duplicate handling matters. |

## Clean Up

Delete `docs_webhook` from **Integration -> Webhooks**. Remove the disposable receiver only when no other lab flow uses it; see [HTTP tutorial cleanup](data-bridge-webhook.md#clean-up).
