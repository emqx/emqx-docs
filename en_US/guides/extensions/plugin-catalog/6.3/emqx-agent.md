# MQTT Agent

MQTT Agent is a plugin that runs inside the EMQX broker. It starts a workflow when a message published to a `$evt/` topic matches the workflow's trigger filter. For example, when a production line reports that an item is ready for inspection, a workflow can fetch inspection data, ask a large language model (LLM) to assess it, and publish or store the result.

- A **pipeline** defines the trigger and the order of the steps. Each matching event starts one pipeline instance.
- A **tool** performs an action, such as publishing an MQTT message, requesting a reply from a device, calling an HTTP endpoint, or querying a database. Each tool has a schema for its inputs, and its configuration can limit which topics or resources it can access.
- A **session** manages the history and state of model interactions. Use an `llm_loop` step when the workflow needs the model to make a decision. Use `call_tool` for a predefined action. A workflow that only uses `call_tool` needs no model provider.

## What It Enables

Use workflows for unattended tasks such as inspecting images, classifying events, enriching messages, or sending alerts. They run within EMQX, where MQTT connectivity, routing, authorization, and telemetry are already available. Each pipeline instance uses OTP fault isolation, and sessions track model usage.

## MQTT Access Control

Before enabling MQTT Agent, configure MQTT authentication and authorization. Set your authorization rules to deny publish and subscribe access by default for topics matching `$evt/#`, `$cap/#`, `$sess/#`, or `$pipe/#`. The `$` prefix affects wildcard matching and provides no access control.

Grant authenticated clients only the permissions they need. For example, allow a device to publish only to its pipeline trigger topic. Keep tool responses, session output, and pipeline events read-only for MQTT clients. See the [plugin README](https://github.com/emqx/emqx/blob/dev-63/plugins/emqx_agent/README.md#mqtt-access-control-acl) for sample ACL rules.

## Quick Start

Create a pipeline that publishes `processed` to `demo/agent/result/done` when a device sends a completion event. This example uses a fixed response so you can verify the entire workflow without an LLM or a database.

### Install and Start the Plugin

Use a test EMQX Enterprise 6.3 instance with the [plugin framework enabled](../../plugins.md). Download the package for your EMQX version from [Download](#download), then [install and start it](../../plugin-management.md). The plugin management UI is at `/api/v5/plugin_api/emqx_agent/ui` on the EMQX Dashboard host and port.

The following steps use the plugin API and [MQTTX CLI](https://mqttx.app/cli). Use an [EMQX API key](../../../api.md#create-api-keys) authorized to manage the plugin's tools and pipelines. Replace the example host, ports, and credentials with your own.

After configuring [MQTT access control](#mqtt-access-control), allow the test client to publish to `$evt/device/device001/done` and subscribe to `demo/agent/result/done`. To monitor pipeline lifecycle events, also allow the client to subscribe to `$pipe/device-done-demo/inst/+/events`.

### Create a Tool and a Pipeline

The tool combines its configured prefix `demo/agent/result/` with the topic suffix passed by the pipeline. Its payload schema accepts a string. Create the tool with the following request.

```bash
curl --fail-with-body -u '<api_key>:<api_secret>' \
  -X POST 'http://127.0.0.1:18083/api/v5/plugin_api/emqx_agent/tools' \
  -H 'Content-Type: application/json' \
  -d '{
  "type": "message__publish",
  "id": "notify-done",
  "desc": "Publish a completion notice",
  "topic_prefix": "demo/agent/result/",
  "payload_schema": "{\"type\":\"string\"}"
}'
```

Create an active pipeline with the trigger filter `$evt/device/+/done`. Its only step calls `message__publish@notify-done` with the suffix `done` and the payload `processed`.

```bash
curl --fail-with-body -u '<api_key>:<api_secret>' \
  -X POST 'http://127.0.0.1:18083/api/v5/plugin_api/emqx_agent/pipelines' \
  -H 'Content-Type: application/json' \
  -d '{
  "pipeline_id": "device-done-demo",
  "active": true,
  "trigger": {
    "topic": "$evt/device/+/done"
  },
  "steps": [
    {
      "id": "notify",
      "type": "call_tool",
      "tool": "message__publish@notify-done",
      "args": {
        "topic": "done",
        "payload": "processed"
      },
      "result_path": "$.notify_result"
    }
  ]
}'
```

### Send a Test Event and Verify the Result

Subscribe to the result topic and keep the subscriber running.

```bash
mqttx sub -h 127.0.0.1 -p 1883 -t 'demo/agent/result/done' -v
```

In another terminal, publish a completion event for `device001`. If the listener requires authentication or TLS, supply the corresponding options in both MQTTX commands.

```bash
mqttx pub -h 127.0.0.1 -p 1883 -t '$evt/device/device001/done' \
  -m '{"device_id":"device001"}'
```

The subscriber receives `processed` on `demo/agent/result/done`. To inspect whether the pipeline completed or failed, subscribe to `$pipe/device-done-demo/inst/+/events` before sending another test event. This filter matches lifecycle events for all instances of the demo pipeline.

## Add a Model Step

When the result depends on interpreting data, configure an AI provider and add an `llm_loop` step to a pipeline. Select the provider and model, describe the task in the step's instructions, and pass the data the model should use. Select only the tools the model needs. The pipeline can use the model's output as input to a subsequent step, such as a database write or MQTT publish. For a complete example with a model and PostgreSQL, see the Apple Box Conveyor in [Demo Pages](#demo-pages).

## MQTT Agent Interface

MQTT Agent uses MQTT topics to provide features. Agent topics use `$` prefixes so they are MQTT system topics and are not matched by ordinary `#` subscriptions.

## Pipelines

A pipeline definition contains an ID, an MQTT trigger, and ordered steps. For each active pipeline, a message on a `$evt/` topic that matches its trigger filter starts a new instance. The plugin decodes the message payload as JSON and makes the result available as `$.event`. If JSON decoding fails, `$.event` is an empty object.

For example, this trigger filter matches completion events from multiple devices:

```text
$evt/device/+/done
```

Pipeline lifecycle events are published as JSON to:

```text
$pipe/<pipeline_id>/inst/<iid>/events
```

Starting with EMQX 6.3.4, MQTT Agent generates pipeline instance IDs (`iid`) and pipeline-generated tool request IDs (`req_id`) from 128-bit random values. They use the prefixes `inst-` and `preq-`, respectively, each followed by 32 lowercase hexadecimal characters. Treat these IDs as opaque values when correlating events and tool calls.

Supported step types:

- `call_tool`: invoke a tool such as MQTT publish, HTTP, PostgreSQL, KV, or stream storage and write its result into context.
- `llm_loop`: send work to a session, expose selected tools as LLM tools, and store the final or structured result when the session replies.
- `break`: stop the pipeline early based on a context value.

### LLM Tool Names

Starting with EMQX 6.3.4, distinct tool references in the same `llm_loop` step must produce distinct LLM tool names. MQTT Agent replaces each byte outside ASCII letters, digits, `_`, and `-` in the `type@id` reference with `_`, then keeps the last 64 characters if the result is longer.

A previously saved pipeline can still load with conflicting names, but it fails when it reaches the affected `llm_loop` step. Before upgrading, check existing steps for conflicts and choose tool IDs that remain distinct after conversion.

### Pipeline Context

The pipeline context is a binary-keyed map shared by all steps in one pipeline instance. It starts with `{event: event_payload}`. Step inputs can reference previous values with JSONPath-like strings such as `$.event.device_id` or `$.inspection.status`; step outputs are written with `result_path` set for the step, for example `$.inspection`.

### Pipeline Logic

When an instance finishes processing its event, it publishes a completion or failure event and exits. Use a persistent [session](#sessions) to retain model conversation history across events, or `kv__*` and `stream__*` tools to store workflow data across events.

Draft pipelines are stored and run only after activation.

### LLM Step Key Expression

To emulate multi-turn dialogs, one may still use `llm_loop` step with a persistent LLM session. In this case, this step for each pipeline instance will use the session identifier by the step's _key expression_. Using different key expressions we may have a single session per `clientid`, topic, or other criteria.

## Tools

Tools are restricted actions that may be used directly by a pipeline step or provided to an LLM step of a pipeline.

Tools are addressed by type and id: `type@id`. Type identifies the tool implementation, e.g. make a HTTP request or query a database. `id` identifies the set of configured options and limitations for the tool.

### Tool Topics

Tool calls are MQTT request/response exchanges. The caller publishes a JSON request to the tool instance request topic (`$cap/<type>/<tool_id>/request/<req_id>`) and waits for a JSON response on the matching response topic (`$cap/<type>/<tool_id>/response/<req_id>`).

Starting with EMQX 6.3.4 (MQTT Agent 1.0.4), percent-encode `type`, `tool_id`, and `req_id` separately in both topics. Leave ASCII letters, digits, and `-._~` unchanged. Encode every other UTF-8 byte as `%` followed by two uppercase hexadecimal digits. For example, `/` becomes `%2F`, `:` becomes `%3A`, `%` becomes `%25`, and a space becomes `%20`. Values in the JSON payload keep their original form.

Suppose you configure a `message__publish` tool with the ID `a/b` and call it with request ID `req-42`.

- Request topic: `$cap/message__publish/a%2Fb/request/req-42`
- Response topic: `$cap/message__publish/a%2Fb/response/req-42`

The plugin ignores request topics with noncanonical encoding or extra topic levels and sends no response. Before upgrading, update the topics that external callers publish to, their response subscriptions, and any exact ACL rules that match the affected topics. The `message__publish@alerts` example below still works because all three values use only unencoded characters.

The tool decodes the request payload, validates the `args` field against the tool input schema, executes the action, and publishes the result to the response topic with the same `req_id`.

For example, invoking `message__publish@alerts` with request ID `req-42` uses:

- `$cap/message__publish/alerts/request/req-42` as the request topic
- `$cap/message__publish/alerts/response/req-42` as the response topic

Assume the `alerts` instance has the topic prefix `factory/line-1/alerts/` and a payload schema that accepts the object below. The caller publishes this request payload to the request topic:

```jsonc
// PUBLISH $cap/message__publish/alerts/request/req-42
{
  "args": {
    "topic": "temperature",
    "payload": {"severity": "warning", "reason": "temperature_high"}
  },
  "iid": "pipeline-instance-id",
  "sid": "session-id",
  "trace_id": "trace-id"
}
```

After publishing the MQTT message, the tool publishes this response payload to the response topic:

```jsonc
// PUBLISH $cap/message__publish/alerts/response/req-42
{
  "req_id": "req-42",
  "trace_id": "trace-id",
  "iid": "pipeline-instance-id",
  "sid": "session-id",
  "tool": {"type": "message__publish", "id": "alerts"},
  "response": {
    "status": "ok",
    "result": {"topic": "factory/line-1/alerts/temperature"}
  }
}
```

### Types, Instances, And Contexts

Tool type is the generic implementation. Tool ID is a configured instance of that implementation. The instance carries a context: fixed configuration that the caller cannot change at invocation time.

For example, `postgresql__query` is a generic PostgreSQL query executor. By itself, it only knows how to render SQL parameters, run a prepared query through an EMQX PostgreSQL connection, and return rows. A configured instance makes it a narrower capability:

```json
{
  "type": "postgresql__query",
  "id": "orders_by_device",
  "desc": "Read recent orders for one device",
  "resource": "pg-main",
  "query": "select id, status, created_at from orders where device_id = ${device_id} order by created_at desc limit 10"
}
```

This creates the tool reference `postgresql__query@orders_by_device`. A pipeline or LLM step can call that reference with `{"device_id": "dev-001"}`, but it cannot choose another database connection, run arbitrary SQL, remove the `where` clause, or change the limit. Those fixed parts live in the instance context associated with `orders_by_device`.

The same pattern applies to other tool types: a `message__publish` instance fixes the publish boundary, an `http` instance fixes the endpoint shape, and stream or KV instances fix the storage target.

### Built-In Tool Types

| Tool type | Purpose |
|---|---|
| `message__publish` | Publish MQTT messages under a configured topic prefix. |
| `message__request` | Send MQTT 5 request/reply messages and wait for a response. |
| `http` | Call external HTTP endpoints with schema-defined input. |
| `image__fetch` | Validate an image URL against a configured base URL and pass it to the model as an attachment. The plugin makes no HTTP request. |
| `postgresql__query` | Execute parameterized PostgreSQL queries through a configured connection. |
| `stream__write` | Write keyed data into an EMQX stream. |
| `stream__read` | Read keyed data from an EMQX stream. |
| `stream__del` | Delete keyed data or clear an EMQX stream. |
| `kv__write` | Write a key-value entry to a last-value EMQX stream. |
| `kv__read` | Read a key-value entry from a last-value EMQX stream. |
| `kv__read_all` | Read all key-value entries from a last-value EMQX stream. |
| `kv__del` | Delete one key-value entry from a last-value EMQX stream. |
| `kv__clear` | Clear all key-value entries from a last-value EMQX stream. |

### Authorize `message__request` Responders

The `message__request` tool sends an MQTT 5 request to a device or service. The responder must publish its reply to the topic specified by the MQTT 5 `Response Topic` property in the request. This reply is separate from the tool result that MQTT Agent publishes to the caller's [tool response topic](#tool-topics).

Starting with EMQX 6.3.4, MQTT Agent generates a 128-bit random `<nonce>` for each reply topic. To group reply topics for authorization, set **Response topic scope (optional)** in the plugin UI or set `response_topic_scope` in the tool configuration.

Grant the responder permission to subscribe to its request topic and publish to its reply topics. The reply topic and required publish permission depend on the scope.

- **Empty scope (default):** The reply topic is `$cap/mqtt_response/<nonce>`. Grant publish access to `$cap/mqtt_response/+`, which matches only unscoped reply topics.
- **Specified scope:** With `foo/bar` as the scope, the reply topic is `$cap/mqtt_response/foo/bar/<nonce>`. Grant publish access to `$cap/mqtt_response/foo/bar/+`. Tools that share a scope also share the corresponding publish grant.

Each scope level must be nonempty and must be free of MQTT wildcards (`+` and `#`), NUL characters, and leading or trailing whitespace. The resulting topic must be a valid MQTT topic name.

::: warning Important Notice
Before upgrading to EMQX 6.3.4, grant responders publish access to the appropriate `$cap/mqtt_response/` topics. Keep the previous `$cap/tmp/response/+` grant until all nodes have upgraded and outstanding requests have completed. Responders that already publish to the exact MQTT 5 Response Topic need no code changes.
:::

### Image Extraction

The `http` and `message__request` tools can extract images from tool responses so multimodal data can be passed to the LLM safely. OpenAI-compatible APIs do not accept images embedded directly in tool response messages, so Agent replaces extracted images in the payload with `Image <id>` placeholders and returns the image data as separate attachments.

Image extraction supports two modes:

- `autodiscover_images`: scans response payloads for `data:image/...;base64,...` values.
- `images`: explicitly selects image locations with paths such as `.image_url` or `.` for the root value.

When an HTTP tool uses `payload_type: "binary"`, binary image responses can also be extracted when the response content type is an image media type such as `image/png`.

#### Autodiscovery example

Assume an HTTP tool returns JSON with an inline data URI:

```json
{
  "inspection_status": "accepted",
  "image_url": "data:image/png;base64,iVBORw0KGgoAAA...",
  "comment": "front camera frame"
}
```

With `autodiscover_images` enabled, the tool reply's `response` object contains the result with images replaced by placeholders, along with the extracted attachments:

```json
{
  "status": "ok",
  "result": {
    "body": {
      "inspection_status": "accepted",
      "image_url": "Image .image_url",
      "comment": "front camera frame"
    },
    "status_code": 200,
    "headers": {"content-type": "application/json"}
  },
  "attachments": [
    {
      "id": ".image_url",
      "type": "image",
      "mime_type": "image/png",
      "data": "iVBORw0KGgoAAA..."
    }
  ]
}
```

The response without `attachments` is further passed to an LLM as the tool response, and `attachments` are passed as additional multimodal data.

#### Explicit path example

If the response has several image-like fields, configure only the one the model should inspect:

```json
{
  "autodiscover_images": false,
  "images": [".inspection.photo"]
}
```

For this response:

```json
{
  "inspection": {
    "photo": "data:image/jpeg;base64,/9j/4AAQSk...",
    "thumbnail": "data:image/jpeg;base64,/9j/2wBD..."
  }
}
```

Only `.inspection.photo` is extracted; `thumbnail` stays as ordinary payload data. The complete `response` object looks like this:

```json
{
  "status": "ok",
  "result": {
    "body": {
      "inspection": {
        "photo": "Image .inspection.photo",
        "thumbnail": "data:image/jpeg;base64,/9j/2wBD..."
      }
    },
    "status_code": 200,
    "headers": {"content-type": "application/json"}
  },
  "attachments": [
    {
      "id": ".inspection.photo",
      "type": "image",
      "mime_type": "image/jpeg",
      "data": "/9j/4AAQSk..."
    }
  ]
}
```

#### Binary response example

If an HTTP tool configured with `payload_type: "binary"` receives raw PNG bytes with `Content-Type: image/png`, the binary is treated as the root "value":

```text
Content-Type: image/png

<raw PNG bytes>
```

The root payload is represented as `Image .` and the PNG bytes are attached separately:

```json
{
  "status": "ok",
  "result": {
    "body": "Image .",
    "status_code": 200,
    "headers": {"content-type": "image/png"}
  },
  "attachments": [
    {
      "id": ".",
      "type": "image",
      "mime_type": "image/png",
      "data": "iVBORw0KGgoAAA..."
    }
  ]
}
```

### Meta-Tools

Meta-tools let trusted workflows manage Agent resources such as tools and pipelines. Starting with EMQX 6.3.4, meta-tools are disabled by default. To use them, set `enable_builder_tools` to `true` in the plugin configuration.

- `agent__create_tool`
- `agent__update_tool`
- `agent__delete_tool`
- `agent__query_tools`
- `agent__create_pipeline`
- `agent__update_pipeline`
- `agent__delete_pipeline`
- `agent__query_pipelines`
- `agent__insert_pipeline_step`
- `agent__update_pipeline_step`
- `agent__delete_pipeline_step`
- `agent__query_providers`
- `agent__query_connections`

## Sessions

Sessions are addressable LLM state machines routed over MQTT topics. A session owns conversation history, pending events, queued requests, tool-call state, and usage counters.

Session traffic uses two topic schemas:

- `$sess/in/<sid>` carries inbound frames to the session.
- `$sess/out/<sid>` carries outbound frames from the session.

Each session is identified by a `sid` (session ID). Persistent session IDs are derived from the step's key expression. Nonpersistent session IDs are derived from the pipeline instance and step.

Starting with EMQX 6.3.4, nonpersistent session IDs use the `pipe-run-` prefix, which is reserved for these sessions. Treat session IDs as opaque values when processing session topics and frames.

Inbound frames on `$sess/in/<sid>`:

| Frame type | Purpose |
|---|---|
| `request` | Start LLM work with provider, model, instructions, input, tools, and persistence settings. |
| `tool_result` | Return the result of a tool call requested by the session. |
| `event` | Add new event context to the next LLM turn. |
| `stop` | Explicitly terminate the session. |

Outbound frames on `$sess/out/<sid>`:

| Frame type | Purpose |
|---|---|
| `intermediate` | Stream an intermediate model chunk before the turn finishes. Carries `chunk_type` such as `content` and the chunk bytes in `chunk`. |
| `tool_request` | Ask the waiting pipeline to invoke a tool through `$cap/...`. |
| `final` | Finish the current LLM turn and return result plus usage counters. |
| `error` | Report a session-side failure, such as an unavailable provider or history compaction error. |

Every outbound frame includes `sid`, `iid`, `trace_id`, and accumulated `usage`. Model reasoning/thinking chunks are not published or retained; content chunks are published as `intermediate` frames.

Enabled persistence means session does not stop after `final` is published. It continues to exist and may receive further requests, forming a multi-turn conversation.

## Management Surface

The main admin UI is served through the plugin API gateway:

```text
/api/v5/plugin_api/emqx_agent/ui
```

The same management surface is available through plugin API paths under `/api/v5/plugin_api/emqx_agent`:

| Path | Purpose |
|---|---|
| `/tools` | List and create tools. |
| `/tools/:type/:id` | Get, update, or delete a tool. |
| `/tools/statuses` | Inspect runtime tool reconciliation status. |
| `/connections` | List and create tool connections. |
| `/connections/:id` | Get, update, or delete a connection. |
| `/connections/:id/start` | Enable and reconcile a connection. |
| `/connections/:id/stop` | Disable and reconcile a connection. |
| `/connections/statuses` | Inspect runtime connection status. |
| `/providers` | List configured AI providers. |
| `/pipelines` | List and create pipeline definitions. |
| `/pipelines/:id` | Get, update, or delete a pipeline. |

Starting with EMQX 6.3.4, plugin API writes and whole-configuration updates reject duplicate tool references (`type@id`), duplicate connection IDs, and duplicate pipeline IDs. They also reject [LLM tool name conflicts](#llm-tool-names) within a step.

If a previously stored configuration contains duplicate tool references, connection IDs, or pipeline IDs, MQTT Agent loads the configuration and uses the first entry for each duplicated key. An API lookup by that key also returns the first entry. Remove duplicate entries before saving configuration changes.

## Demo Pages

Apple Box Conveyor simulates an AI workflow that inspects apple boxes. Starting with EMQX 6.3.4, the demo is available as a standalone HTML file in the EMQX source repository.

Use a dedicated test instance with the plugin running, a reachable PostgreSQL database, and an MQTT WebSocket listener. From the EMQX source repository root, serve the demo files locally.

```bash
python3 -m http.server 8000 --bind 127.0.0.1 --directory plugins/emqx_agent/examples
```

Keep the server running. In another terminal at the repository root, set the API key for your OpenAI-compatible model provider.

```bash
export OPENAI_API_KEY='sk-...'
```

Optional environment variables:

| Variable | Default | Purpose |
|---|---|---|
| `EMQX_BASE_URL` | `http://localhost:18083/api/v5/plugin_api/emqx_agent` | MQTT Agent plugin API base URL. |
| `EMQX_CORE_BASE_URL` | `http://localhost:18083/api/v5` | EMQX core API base URL for AI provider management. |
| `EMQX_API_CREDS` | `key:secret` | Basic-auth API credentials. |
| `OPENAI_BASE_URL` | `https://api.openai.com/v1` | OpenAI-compatible API base URL. |
| `OPENAI_MODEL` | script-specific default | Model used by the demo pipeline. |
| `PGHOST`, `PGPORT`, `PGDATABASE`, `PGUSER`, `PGPASSWORD` | `pgsql`, `5432`, `mqtt`, `root`, `public` | PostgreSQL connection used by demo tools. |

Run the demo setup script.

```bash
python3 plugins/emqx_agent/demo_apple_box_init.py
```

The script recreates the named demo resources, including the `apple-inspector` AI provider, PostgreSQL connection, tools, database table, and active `apple-box-inspection` pipeline.

Open the [Apple Box Conveyor page](http://127.0.0.1:8000/apple-box.html). Set **Broker WS** to your EMQX MQTT WebSocket URL and select **Connect**. The default URL is `ws://localhost:8083/mqtt`.

For Pipeline Builder setup and demo cleanup instructions, see the [plugin README](https://github.com/emqx/emqx/blob/dev-63/plugins/emqx_agent/README.md#demo-pages).

## Build And Test

Build the plugin from the repository root:

```bash
make plugin-emqx_agent
```

Run this plugin's Common Test suites:

```bash
./scripts/ct/run.sh --app plugins/emqx_agent
```

The command above does not forward host API key environment variables, so LLM-backed demo suites are skipped. To run them with the default provider, pass `OPENAI_API_KEY` into the container command:

```bash
./scripts/ct/run.sh --app plugins/emqx_agent -- env OPENAI_API_KEY="$OPENAI_API_KEY" make plugins/emqx_agent-ct
```

For another provider, also pass `EMQX_AGENT_TEST_LLM_PROVIDER` and its API key.

## Development

Build, install, enable, and start the plugin in that node:

```bash
plugins/emqx_agent/script/start_dev.sh
```

The admin UI is available through the plugin API gateway at:

```text
/api/v5/plugin_api/emqx_agent/ui
```

<!-- PLUGIN-DOWNLOADS:BEGIN (auto-generated, do not edit) -->

## Download

Tarballs for each EMQX release:

| EMQX Version | Plugin Version | Package |
|---|---|---|
| 6.3.0 | 1.0.0 | [emqx_agent-1.0.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.0/emqx_agent-1.0.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.0/emqx_agent-1.0.0.sha256)) |
| 6.3.1 | 1.0.0 | [emqx_agent-1.0.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.1/emqx_agent-1.0.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.1/emqx_agent-1.0.0.sha256)) |
| 6.3.2 | 1.0.0 | [emqx_agent-1.0.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.2/emqx_agent-1.0.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.2/emqx_agent-1.0.0.sha256)) |
| 6.3.3 | 1.0.0 | [emqx_agent-1.0.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.3/emqx_agent-1.0.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.3/emqx_agent-1.0.0.sha256)) |
| 6.3.4 | 1.0.4 | [emqx_agent-1.0.4.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_agent-1.0.4.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_agent-1.0.4.sha256)) |

<!-- PLUGIN-DOWNLOADS:END -->
