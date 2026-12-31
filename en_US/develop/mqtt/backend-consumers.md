---
description: "Design a backend MQTT service that distributes work, handles retries, and verifies database writes as traffic increases."
---

# Design Backend MQTT Consumers

Suppose devices publish jobs to `factory/jobs`. A processing service writes each job to a database, and an audit service records every job independently. Each service needs its own copy, but only one instance of the processing service needs to handle each job.

## Choose How to Consume Messages

Give the audit service an ordinary subscription to `factory/jobs`. Have the processing instances subscribe to `$share/processors/factory/jobs`. EMQX selects one member of the matching group for each publication. Publishers always use `factory/jobs`.

If the service must collect jobs before any instance subscribes, consider a [message queue](../message-queue/message-queue-concept.md). To replay historical data, consider [MQTT Streams](../mqtt-stream/mqtt-stream-concept.md). Compare their [delivery and storage models](./advanced-messaging.md#choose-a-delivery-and-storage-model).

If you only need to forward data to a database, Kafka, an HTTP endpoint, or another MQTT broker, check whether a [data integration](../data-integration/data-bridges.md) can handle the task directly.

Use [rule events](../data-integration/rule-sql-events-and-fields.md) to monitor client connections and disconnections. You can also subscribe to [system topics](../../guides/observability/mqtt-system-topics.md) for these events, broker status, and message statistics.

For example, a monitoring service can distribute connection events with `$share/monitors/$SYS/brokers/+/clients/+/connected`. Check that EMQX publishes these events and that the clients can subscribe to the underlying filter. A connection event tells you that a client connected. It does not tell you whether the client completed a job.

EMQX publishes client connection and disconnection events on system topics at QoS 0. Subscribers can miss events, so do not rely on these notifications alone for a complete event history. If you use rule events, check how each configured action handles delivery failures and retries.

## Configure Identity and Permissions

Give each active instance a unique Client ID. Use [authentication](../authentication/index.md) to verify its identity and [authorization](../authorization/index.md) to restrict its access. For example, the processing instances need permission to subscribe to `factory/jobs` without the group prefix. Use the same group name and filter for all instances that share the work.

Limit access control list (ACL) rules to the topics and operations each instance needs. Measure authorization lookup latency under the expected workload, especially if you use an external authorization backend.

## Choose Session and Acknowledgment Settings

For replaceable instances, consider setting Session Expiry Interval to `0` in MQTT 5.0 or Clean Session to `true` in MQTT 3.1.1. To resume a session after a short outage, set a nonzero Session Expiry Interval and reconnect with Clean Start set to `false` in MQTT 5.0. In MQTT 3.1.1, set Clean Session to `false`. In both cases, reuse the Client ID before the session expires. A disconnected subscriber with an unexpired in-memory session can still receive assignments. Review [how EMQX handles disconnected subscribers](./shared-subscriptions.md#handle-disconnected-subscribers).

Check when your MQTT library acknowledges messages. If it acknowledges a job before the database transaction commits, a failed write can leave the job incomplete even though EMQX received the acknowledgment. Plan how to recover failed writes. MQTT QoS 1 and 2 alone cannot guarantee exactly-once processing in the database.

Make retries idempotent. For example, have the publisher assign a stable job ID and store it with the result in the same transaction. Enforce a unique constraint on the ID so that retrying the same job cannot insert a second result.

## Size the Consumer Pool

Measure the publish rate, payload size, number of matching subscriptions, processing time, acknowledgment latency, and queue growth under a representative load. Increase the load gradually and watch for [slow subscribers](../../guides/observability/slow-subscribers-statistics.md). Add instances before a persistent backlog builds up. Check whether the database can sustain the additional writes.

A client can both publish and subscribe. Separate connections can help isolate buffering when one operation slows down the other. If you add publishing connections, decide how to distribute messages and review the [effect on message order](./message-ordering.md). [Rate limits](../../guides/rate-limit.md) can control traffic but cannot store excess messages. A full queue can still drop messages.

## Verify Delivery and Recovery

Use a test database and start below the measured capacity of one instance.

1. Start the audit client and one processing instance. Check each SUBACK result to confirm that EMQX granted both subscriptions.
2. Publish jobs with distinct IDs to `factory/jobs`. Compare the published IDs with the audit records and committed database results.
3. Add a second processing instance to the same group. Wait for its subscription to succeed, then publish another batch of jobs with new IDs. Check how EMQX distributes jobs under the configured dispatch strategy and verify that each job produces one committed result. The two instances might receive different numbers of jobs, and some strategies can send the entire batch to one instance.
4. Disconnect one instance and continue publishing jobs with new IDs while it is offline. Reconnect it with the intended session settings. Check for delays, duplicate deliveries, queue growth, and missing results.
5. Simulate a failed database write. Verify that the recovery procedure eventually commits the job exactly once.

If results are missing, reduce traffic. Use [log traces](../../guides/observability/tracer.md), [session queues](../design/inflight-window-and-message-queue.md), and [shared subscription checks](./shared-subscriptions.md#check-compatibility-and-troubleshoot-delivery) to locate the failure.
