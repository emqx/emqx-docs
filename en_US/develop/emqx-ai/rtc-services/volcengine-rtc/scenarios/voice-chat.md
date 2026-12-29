---
title: Pure Voice Conversation Scenarios
---

<span id="pure-voice-conversation-scenarios"></span>

# Design a Voice Conversation

Build a conversation in which a user speaks to an RTC client and hears an AI response. Use this as the baseline before adding device control or event announcements.

This scenario uses Volcengine RTC with ASR, an LLM, and TTS. EMQX is needed when the application also exchanges MQTT data or invokes device tools; ordinary voice transport does not pass through the broker.

<span id="flow-diagram"></span>

## Follow the Conversation Path

![Pure voice conversation flow](./voice-chat.png)

1. Your server issues an RTC token bound to the client, room, and application.
2. The client joins that room, publishes microphone audio, and subscribes to the agent's audio.
3. Your server starts a voice task for that room and target user.
4. ASR transcribes speech. The configured model receives the turn and produces text.
5. TTS synthesizes the response; the client plays the remote audio track.
6. When the user finishes, stop the provider task, stop media capture, and leave the room.

Use [install and test](../installation-and-testing.md) for SDK calls and [API reference](../api.md) for session configuration.

<span id="typical-scenarios"></span><span id="smart-speakers-—-the-home-information-hub"></span><span id="in-vehicle-assistant-—-hands-free-driving"></span><span id="language-learning-—-ai-conversation-practice"></span><span id="child-companionship-—-educational-interaction-and-bedtime-stories"></span>

## Decide What the Application Must Supply

| Application | Conversation Can Provide | Additional Implementation Required |
| --- | --- | --- |
| Home speaker or information terminal | Questions and spoken answers | Current weather/news retrieval; a persistent scheduler for alarms |
| In-vehicle assistant | Spoken interaction with an application | Navigation, calling, media, and vehicle permissions and controls |
| Language practice | A configured conversation and response style | Curriculum, progress storage, and feedback evaluation |
| Educational or companion device | Stories and explanations | Audience-appropriate content settings and account/session management |

A spoken statement such as “the alarm is set” is not evidence that a scheduler or device performed the operation. Move tasks with side effects to the [voice control workflow](voice-control-hardware.md).

<span id="technical-highlights"></span><span id="applicable-devices"></span>

## Tune and Measure the Experience

| Requirement | Design Choice | Verify |
| --- | --- | --- |
| Conversation continuity | Configure prompt and history within the model's context limit. | A follow-up refers to the intended earlier turn |
| Turn completion | Tune VAD against expected pauses and background noise | Speech is not cut off; long silence does not keep a turn open indefinitely |
| Interruption | Choose automatic speech interruption or application-controlled interruption. | Speak during playback and confirm the intended behavior |
| Voice and persona | Configure supported TTS voice and model instructions. | Requested language and pronunciation are intelligible |
| Latency | Measure capture, ASR, model, TTS, and playback stages | Record actual response times for the deployment; do not assume a one-second guarantee. |

Audio devices need a microphone, speaker, a supported client SDK, network access, and sufficient resources for the chosen media configuration. A screen and camera are optional for a voice-only task. Check echo cancellation and playback behavior on the actual speaker, mobile, watch, TV, or embedded platform you deploy.

## Verify and Recover

Test a complete spoken turn, a follow-up, an interruption, and leaving/rejoining the room. A successful room join proves RTC admission only; confirm an ASR result and audible TTS response as separate checkpoints.

If there is no response, follow the path in order: microphone capture, audio publication, ASR permission/configuration, CustomLLM callback, TTS configuration, remote subscription, and audio playback. The [troubleshooting table](../installation-and-testing.md#troubleshoot-by-checkpoint) identifies the relevant failure boundary.
