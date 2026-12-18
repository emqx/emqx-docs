---
description: "Create and test an MQTT temperature alert in EMQX Flow Designer."
---

# Create a Data Flow Visually

Build a flow that republishes an alert when a sensor reports a temperature of **40°C or higher**. Test both a matching and a nonmatching message before using the flow with live traffic.

Flow Designer and the Rules page provide two views of the same rule. After saving a flow, open the corresponding rule under **Integration** → **Rules** to inspect its generated SQL and actions. After you [create a rule in the SQL editor](../data-integration/rule-get-started.md), open **Integration** → **Flow Designer** to view its graph.

## Before You Begin

Use an EMQX Dashboard account with permission to manage data integrations. Set up an MQTT client that can publish to `sensor/temperature` and subscribe to `alert`. Use a test deployment where other rules and clients do not publish to these sample topics.

## Build the Alert Flow

1. In EMQX Dashboard, open **Integration** → **Flow Designer** → **Create Flow**.
2. Drag a **Messages** node from **Source** onto the canvas. Set the topic to `sensor/temperature` and save the node.
3. Drag a **Data Processing** node from **Processing**. Select `payload.device_id` and `payload.temperature`, with aliases `device_id` and `temperature`. Add a row, enter `timestamp` in **Field**, select `format_date` in **Transform**, and enter `date` in **Alias**. Set the function parameters as follows.

   | Field | Value |
   | --- | --- |
   | Time Unit | `millisecond` |
   | Time Offset | `+00:00` |
   | Date Format | `%Y-%m-%d %H:%M:%S.%6N%z` |
   | Timestamp | `timestamp` |

   Save the node. EMQX supplies `timestamp` as the message event timestamp. See [Rule SQL functions](../data-integration/rule-sql-builtin-functions.md) for other time zones and formats.

4. Drag a **Filter** node from **Processing**. Add a condition with field `payload.temperature`, operator `>=`, and numeric value `40`. Save the node.
5. Drag a **Republish** node from **Sink**. Set the topic to `alert`, leave **Retain** disabled, and set the payload to the following template.

   ```text
   ${device_id} device reported a high temperature of ${temperature}°C at ${date}.
   ```

   Save the node.

6. Connect **Messages → Data Processing → Filter → Republish**. For each connection, drag from the upstream node's right connector to the downstream node's left connector. Click **Save** in the upper right to save the entire flow.

   ![Flow Designer canvas showing the Messages, Data Processing, Filter, and Republish nodes connected in order](./assets/flow_created.png)

## Test the Flow

Use [MQTTX](https://mqttx.app/) or the Dashboard's **Diagnostic Tools → WebSocket Client**. Connect using the transport, host, port, and credentials configured for your listener. For a WebSocket client, use an MQTT over WebSocket listener.

1. In your MQTT client, subscribe to `alert` and wait for the subscription to succeed.
2. If you just saved the flow and are still in the editor, click **Start Test** next to **Save**. If you are starting from the **Flows** page, select a node in the saved flow and click **Edit** at the bottom of the node panel. Then click **Start Test** in the editor. Keep the test panel open while you publish messages.

   ![Flow Designer test panel with Input Simulated Data and Stop Test controls](./assets/start_test.png)

3. Publish the following JSON payload to `sensor/temperature`.

   ```json
   {"device_id":"docs-temperature-001","temperature":39,"humidity":60}
   ```

   The test panel records a **Message Publish** event for the input. The temperature is below the threshold, so the subscriber should receive no alert for `docs-temperature-001`.

4. Publish a second payload to the same topic.

   ```json
   {"device_id":"docs-temperature-002","temperature":40,"humidity":60}
   ```

   A message at exactly `40°C` passes because the filter uses `>=`. The test panel should show a successful **Message Publish** entry. Select it and expand **Rule Execution and Output** and **Republish** to inspect the execution details. The subscriber should receive an alert on `alert` containing `docs-temperature-002`, `40°C`, and the formatted timestamp.

To test with simulated input, select **Input Simulated Data** in the test panel and set the topic and payload to the same values. Tests that execute actions can publish to real destinations. Use test topics and test downstream systems.

## Understand and Edit the Graph

| Component | Use it for |
|---|---|
| Messages source | MQTT publications selected by a topic or wildcard filter |
| Event source | Broker/client events; see [Rule SQL events and fields](../data-integration/rule-sql-events-and-fields.md) |
| External source | Inbound data from supported MQTT, Kafka, GCP Pub/Sub and RabbitMQ integrations; see [Choose an integration](../data-integration/data-bridges.md#choose-an-integration) |
| Data Processing | Field selection and [Rule SQL functions](../data-integration/rule-sql-builtin-functions.md); switch to expression mode for SQL expressions |
| Filter | Conditions such as `>`, `<`, `<=`, `>=`, `<>`, `!=`, `=`, `=~`; place it after processing |
| AI processing | External model calls; start with [Choose an LLM node](llm-based-data-processing.md) |
| Republish | Publish the selected output to an MQTT topic on EMQX |
| Console Output | Inspect output in logs during development; avoid logging sensitive payloads |
| External sink | Send selected output to a configured integration |

A flow needs at least one input node and one output node. Add processing nodes when you need to select, transform, or filter data. Multiple inputs can feed a flow; the visual editor supports one Data Processing node and one Filter node in the ordinary processing path. AI nodes add model processing to that path. Follow the editor's connection validation.

The Flows page also shows workflows created in Webhook. Refresh the page after editing a rule elsewhere.

Click a node to change its settings. To remove a node, hover over it and click its delete icon. Use the edit icon beside the generated flow ID to set a name and description. Save the whole flow after edits. Use the node **Overview** tab for its available statistics, and the test panel for the selected input's execution details.

## Troubleshoot and Clean Up

| Symptom | Check |
|---|---|
| Rule is not matched | Exact topic, enabled rule, valid JSON and case-sensitive field names |
| A 40°C input does not pass | Confirm the operator is `>=` and the comparison value is numeric |
| Output contains missing fields | Check selected field aliases and `${...}` references |
| Rule passes but no subscriber receives the alert | Output topic, subscriber authorization, active subscription and action errors |
| Unexpected repeated outputs | Look for overlapping rules and ensure output topics cannot re-enter the input filter |

After testing, click **Stop Test** and disconnect the MQTT client. Delete the sample flow if you no longer need it. Before deleting a shared connector, confirm no other rules or actions use it.
