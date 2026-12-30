---
prev:
  text: 'Telemetry'
  link: '../guides/telemetry/telemetry'
---

# Developer Guides

The Developer Guides help you connect clients to EMQX, process MQTT messages, integrate with external systems, and use advanced features.

- [Client Connections](./clients/overview.md) helps you choose a connection type, test MQTT connections and message delivery, and configure TLS and mutual TLS.

- [Client SDK](./connect-emqx/introduction.md) provides examples for connecting MQTT clients written in C, Java, Go, Python, and JavaScript.

- **Client Tools and Applications** covers connecting to EMQX and using its MQTT data with [curl](./connect-emqx/curl.md), [Node-RED](./connect-emqx/node-red.md), [Apache Airflow](./connect-emqx/apache-airflow.md), [Apache NiFi](./connect-emqx/apache-nifi.md), and [PI Connector for MQTT](./connect-emqx/aveva-pi-system.md).

- [MQTT Messaging](./mqtt/overview.md) helps you choose a messaging feature, [configure connections and delivery](./mqtt/basics.md), [handle message ordering](./mqtt/message-ordering.md), and [subscribe to multiple topics](./mqtt/wildcard-subscriptions.md).

- **Rules and Transformations** covers [how rules work](data-integration/rules.md), [filtering and republishing messages](data-integration/rule-get-started.md), [creating data flows visually](flow-designer/introduction.md) with Flow Designer (an EMQX Enterprise feature), and [validating and transforming data](data-integration/smart-data-hub.md). It also covers [rule management](data-integration/manage-rules.md), [delivery and failure handling](data-integration/delivery.md), and [Rule SQL](data-integration/rule-sql-syntax.md).

- [Connectors](data-integration/data-bridges.md#choose-an-integration) help you connect EMQX to external systems such as databases, message queues, and cloud services using Sink and Source components.

- [Tutorials](./tutorial/tutorial.md) provides practical guides for MQTT programming and common EMQX development scenarios.

- [Advanced Features](./advanced-features.md) introduces subscription filters, Message Queue, MQTT Streams, MQTT over WebSocket, MQTT over QUIC, Cluster Linking, multi-protocol gateways, and client attributes.

- [AI Integrations](./emqx-ai/overview.md) explains how to process MQTT messages with LLMs, connect agents and device tools through A2A and MCP, and build real-time voice applications.

- [File Transfer](./file-transfer/introduction.md) shows how to upload and verify files over MQTT, [configure file transfer](./file-transfer/broker.md), and develop a file transfer client.

- [Architecture](./architecture-introduction.md) covers EMQX clustering, durable storage, the inflight window and message queue, and message retransmission.

- [MQTT Reference](./mqtt-reference.md) provides reference information for MQTT protocol versions, terminology, features, and reason codes.
