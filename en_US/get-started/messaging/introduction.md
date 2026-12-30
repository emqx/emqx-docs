# Publish/Subscribe

In the [publish/subscribe model](./mqtt-concepts.md#publish-subscribe-pattern), clients exchange messages through EMQX. For example, a sensor publishes a temperature reading to `factory/line1/temperature`. EMQX forwards it to clients with matching subscriptions. A monitoring application can subscribe once and receive updates without polling the sensor. Clients can also exchange status updates and commands.

<img src="./assets/pub-sub-pattern.png" alt="EMQX routes messages from publishers to subscribers" style="zoom:35%;" />

[Publish and subscribe with two clients](../publish-subscribe.md), then use the [MQTT Messaging](../../develop/mqtt/overview.md) guide to choose how to route and retain messages.

## Extended Publish/Subscribe Capabilities

Review the [MQTT core concepts](./mqtt-concepts.md), then try the following features:

- [Shared Subscription](./mqtt-shared-subscription.md)
- [Retained Message](./mqtt-retained-message.md)
- [Will Message](./mqtt-will-message.md)
- [Topic Wildcards](./mqtt-wildcard-subscription.md)

### MQTT Extensions in EMQX

In addition to the native MQTT features, EMQX provides several extended capabilities that build on or enhance the basic pub/sub model. These features are designed to handle advanced messaging patterns, offline consumption, topic management, and more:

- [Exclusive Subscription](./mqtt-exclusive-subscription.md)
- [Delayed Publish](./mqtt-delayed-publish.md)
- [Auto Subscribe](./mqtt-auto-subscription.md)
- [Topic Rewrite](./mqtt-topic-rewrite.md)
- [Subscription Filters](../../develop/subscription-filter/subscription-filter-concept.md)
- [Message Queue](../../develop/message-queue/message-queue-concept.md)

### Subscription Filters (Advanced)

[Subscription Filters](../../develop/subscription-filter/subscription-filter-concept.md) is an advanced feature introduced in EMQX 6.2 that extends the MQTT 5.0 pub/sub model with content-based filtering at the subscription level. By appending a filter expression to a topic filter, subscribers can instruct EMQX to deliver only messages whose MQTT 5.0 User Properties satisfy the specified conditions.

This enables precise, server-side message routing without requiring separate topic hierarchies or changes to publishers:

- Filter on any MQTT 5.0 User Property key-value pair
- Combine multiple conditions with logical AND (`&`)
- Fully server-side with no client-side filtering logic required

### Message Queue (Advanced)

[Message Queue](../../develop/message-queue/message-queue-concept.md) is an advanced feature introduced in EMQX 6.0 that extends the MQTT pub/sub model with durable and asynchronous message queuing capabilities. It allows messages to be stored even when subscribers are offline and supports advanced dispatch strategies and message compaction through Last-Value Semantics.

Unlike shared subscriptions or retained messages, Message Queues provide:

- Durable message persistence independent of client connection state
- Configurable queue lifecycle and message Time-to-Live (TTL)
- Queue-based delivery semantics with fine-grained control
