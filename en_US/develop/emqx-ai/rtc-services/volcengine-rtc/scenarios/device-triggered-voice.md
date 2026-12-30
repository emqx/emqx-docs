---
title: Device-Initiated Voice Feedback Scenarios
---

<span id="device-initiated-voice-feedback-scenarios"></span>

# Announce Device Events through RTC

Receive an MQTT event, decide whether to announce it, and submit text to an existing Volcengine voice task. The application performs event selection and room routing; EMQX and RTC do not create that business logic automatically.

<span id="flow-diagram"></span>

## Follow the Event Path

![Device-triggered voice feedback flow](./device-triggered-voice.png)

The receiving client must already be in the intended room with audio playback active, and the voice task must have been started. Keep its `AppId`, `RoomId`, and `TaskId` together. An MQTT connection or accepted provider request does not prove that a person heard the announcement.

<span id="key-technical-points"></span>

## Build One Event-to-Announcement Route

1. Have the application subscribe to the authorized MQTT event topic before publishing a test event.
2. Validate the event's device identity, event ID, timestamp, and payload. Deduplicate repeated event IDs and reject stale events according to the application policy.
3. Resolve the authorized room and active task from server-side state. Do not accept arbitrary provider task IDs from device payloads.
4. Generate concise text. A deterministic template is sufficient for known event types; use a model only where interpretation or wording adds value.
5. Send a signed `UpdateVoiceChat` request from the application server:

```json
{
  "AppId": "your-rtc-app-id",
  "RoomId": "your-active-room-id",
  "TaskId": "your-active-task-id",
  "Command": "ExternalTextToSpeech",
  "Message": "Device demo-light has completed its self-test.",
  "InterruptMode": 2
}
```

Use the provider API version configured for that task. The [API integration reference](../api.md#updatevoicechat) describes signing, command names, and errors. The companion demo proxy does not expose `UpdateVoiceChat`; implement an authorized server endpoint if your application needs this flow.

## Choose an Announcement Priority

| `InterruptMode` | Behavior | Suitable Application Policy |
| --- | --- | --- |
| `1` | Interrupt current thinking or speech and execute immediately | Events your application explicitly allows to interrupt |
| `2` | Wait for the current interaction to complete. | Routine announcements that should preserve the conversation |
| `3` | Drop the text when the agent is already interacting. | Optional hints that can be skipped |

These values control provider interaction scheduling. They do not create durable event storage, retry logic, delivery acknowledgments, or escalation to push/SMS/phone systems. Implement those separately if the application requires them.

<span id="typical-scenarios"></span><span id="industrial-monitoring-—-real-time-incident-alerts"></span><span id="child-care-—-safety-and-companionship"></span><span id="flexibility-of-the-ai-agent"></span><span id="comparison-with-traditional-rule-based-approaches"></span><span id="applicable-devices"></span>

## Choose Rules or Model-Generated Text

| Need | Implementation Choice |
| --- | --- |
| Known threshold and exact message | A validated rule and text template |
| Summarize several related observations | An agent with bounded input context and verified output |
| Avoid repeat announcements | Event deduplication, cooldowns, and state tracking |
| Notify several channels | An application dispatcher with independent results per channel |
| Adapt voice or wording | TTS configuration and application prompt/template selection |

Industrial monitoring, care devices, watches, vehicles, retail displays, and speakers can use this pattern when they have a supported audio endpoint. For alarms or safety notifications, keep the existing dependable notification path; generated speech is an additional channel. Do not infer reduced false alarms or successful physical mitigation from an AI-generated message.

## Verify and Clean Up

Publish a synthetic event with a unique event ID. Record receipt by the subscriber, the resolved room/task, the provider request ID, and audible playback on the intended client. Repeat the event ID and confirm the deduplication policy. Exercise an inactive room, a provider error, and a low-priority event during active conversation; verify the application's retry/drop result.

Disable the test event route, remove its temporary subscription, and stop the voice task when the listening session ends. See [stop and release resources](../installation-and-testing.md#stop-and-release-resources).
