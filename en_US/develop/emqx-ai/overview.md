<span id="emqx-ai"></span>

# AI Integrations

Choose a path for processing MQTT data with a model, exposing device tools, coordinating agents, or adding real-time voice. Start with the component that produces the result you need.

EMQX carries MQTT messages and provides the broker features described below. Model inference, audio/video processing, and device actions require the corresponding provider, service, or application.

## Choose Your Task

| Goal | Start Here | What to Deploy |
| --- | --- | --- |
| Classify, summarize, or enrich MQTT payloads | [Choose an LLM processing provider](../flow-designer/llm-based-data-processing.md) | EMQX Flow Designer/rules, a supported model provider, and an output destination. |
| Let an AI application call tools on a device | [MCP over MQTT](mcp-over-mqtt/overview.md) | An MCP host/client and a device-side MCP server using an MQTT-capable SDK. |
| Connect an HTTP-based MCP client to MQTT device tools | [MCP Bridge](mcp-bridge/overview.md) | A compatible Bridge plugin and the MQTT tool servers. Check the plugin's version requirements. |
| Discover agents and exchange tasks | [A2A over MQTT](a2a-over-mqtt/overview.md) | EMQX A2A Registry plus agents implementing the documented transport. |
| Build voice interaction with Volcengine RTC | [Volcengine voice quick start](rtc-services/volcengine-rtc/quick-start.md) | The demo backend/frontend, RTC/model services, and optionally MQTT device tools. |
| Build voice interaction with OpenAI Realtime | [Realtime voice quick start](rtc-services/gpt-realtime/quick-start.md) | A backend that provisions sessions, a browser/device media client, and the Realtime API. |
| Send recordings, images, or diagnostic files from a device | [File transfer over MQTT](../file-transfer/introduction.md) | EMQX file transfer, a client implementing its command protocol, and local or S3-compatible storage. |

For data processing, each provider has a direct guide: [OpenAI](../flow-designer/openai-node-quick-start.md), [Anthropic](../flow-designer/anthropic-node-quick-start.md), and [Gemini](../flow-designer/gemini-node-quick-start.md). Use [Flow Designer](../flow-designer/introduction.md) to connect the input, processing step, and output; use the [LLM reference](../flow-designer/llm-processing-reference.md) for request and failure behavior.

<span id="an-intelligent-iot-architecture-centered-on-emqx-and-rtc-services"></span>

## Place Each Component in the Data Path

<img src="./assets/overview2.png" alt="Device, MQTT, RTC, and application layers" width="2136" height="880" style="height: auto;" />

| Layer | Responsibility | Design Decision |
| --- | --- | --- |
| Device inputs | Sensors publish state and events; microphones and cameras capture media. | Decide which readings, timestamps, identity, and context the application needs. |
| MQTT communication | EMQX authenticates clients, applies topic permissions, and routes messages. | Define topic ownership, delivery requirements, and tenant boundaries. |
| Model and application | An application or processing step combines device data with permitted external knowledge and invokes a model. | Select the model, input policy, validation, and failure path. |
| Audio/video service | The RTC or Realtime service handles the media path. | Select supported client media, authentication, and session lifecycle. |
| Device tools | An MCP server exposes specific operations; the MCP host/client invokes them. | Authorize the caller and validate arguments before changing device state. |
| Agent coordination | Agent Cards support discovery; agents exchange requests and results through the A2A transport. | Implement task state, timeouts, and application-level result handling. |

An MQTT acknowledgement, a model response, and a completed device action are different checkpoints. For a control workflow, verify the device's resulting state and report it to the caller. For an event workflow, measure the complete path from sensor event to application response instead of assuming a latency guarantee from the messaging protocol.

<span id="core-of-ai-hardware-real-time-accurate-and-context-rich-perception-with-multimodal-interaction"></span><span id="multi-source-data-enabling-ai-to-understand-the-real-world"></span><span id="real-time-event-awareness-understanding-changes-at-the-millisecond-level"></span><span id="perception-emqx-as-the-provider-of-real-time-context-for-ai-world-models"></span><span id="further-reading"></span>

### Supply Useful Context

Include the device identity, observation time, and relevant units with sensor readings. Combine them with approved cloud knowledge or application context only when the task needs it. A model does not learn the current device state merely because the device is connected to EMQX.

Use rules or application logic to select meaningful state changes before invoking a model. Keep deterministic calculations and safety-critical decisions in validated code. Treat model output as input to a validation step, particularly when it can trigger a physical action.

<span id="multimedia-interaction-enabling-natural-human–machine-communication"></span><span id="hearing-seeing-and-speaking-audio-and-video-stream-access-and-processing"></span><span id="further-reading-1"></span>

### Keep Media and Control Responsibilities Clear

For the voice examples, audio follows the RTC/Realtime media path. MQTT carries device events and tool-control messages when the scenario uses them. File transfer handles completed binary files; it does not replace a live audio/video session.

<span id="six-essential-elements-for-building-intelligent-hardware"></span><span id="input-capabilities"></span><span id="output-capabilities"></span>

### Connect Device Inputs to Actions

A device can combine sensor readings, speech from a microphone and images from a camera. For example, an edge application can suppress noise and cancel echoes before speech recognition. An LLM can interpret the transcript, or a vision-language model (VLM) can use an image alongside the text. The application can then synthesize a spoken reply or call a tool to adjust the volume or activate the camera.

<img src="./assets/overview1.png" alt="Sensor, voice, and visual inputs and device responses" width="1280" height="820" style="height: auto;" />

<span id="understanding-integrating-llms-and-vlms"></span>

For application-side model integration, see [Qwen](https://www.aliyun.com/product/tongyi) and [Doubao](https://www.volcengine.com/product/doubao). Check API compatibility before using a Flow Designer node.

<span id="action-mcp-device-control-—-the-bridge-between-ai-and-devices"></span><span id="further-reading-2"></span>

### Control Devices and Coordinate Agents

Use [MCP over MQTT](mcp-over-mqtt/overview.md) to expose a device operation as a tool. Check the execution result before reporting success.

<img src="./assets/overview3.png" alt="MCP device control" width="1920" height="285" style="height: auto;" />

<span id="coordination-a2a-over-mqtt-—-agent-to-agent-collaboration"></span><span id="further-reading-3"></span>

For a task involving multiple agents, use [A2A over MQTT](a2a-over-mqtt/overview.md) to discover agents and exchange tasks. For the media path, see [Volcengine RTC](rtc-services/volcengine-rtc/overview.md).

<span id="typical-intelligent-agent-interaction-scenarios"></span>

## Choose a Voice or Device Scenario

| Scenario | Path to Follow | Success Signal |
| --- | --- | --- |
| Voice conversation | [Pure voice conversation](rtc-services/volcengine-rtc/scenarios/voice-chat.md) | The user speaks, receives a response, and the session can be stopped. |
| Voice-controlled hardware | [Voice control](rtc-services/volcengine-rtc/scenarios/voice-control-hardware.md) | An authorized tool call changes the intended device state and returns the result. |
| Device-triggered voice feedback | [Device-triggered scenario](rtc-services/volcengine-rtc/scenarios/device-triggered-voice.md) | A selected sensor event produces the expected voice response without a feedback loop. |

The linked samples have specific provider and component versions. Adding camera input, another model, or another hardware platform requires checking that provider's supported API and adapting the application; it is not implied by enabling an EMQX feature.

## Find an MCP SDK

Choose the SDK for your application or device:

- [Python](sdks/mcp-sdk-python.md)
- [TypeScript](sdks/mcp-sdk-typescript.md)
- [Erlang](sdks/mcp-sdk-erlang.md)
- [ESP32 C](sdks/mcp-sdk-esp32-c.md)
- [C with Paho MQTT](sdks/mcp-sdk-paho-c.md)
- [Kotlin](sdks/mcp-sdk-kotlin.md)

For protocol work, use the [MCP architecture](mcp-over-mqtt/architecture.md), [transport specification](mcp-over-mqtt/specification.md), and [A2A architecture](a2a-over-mqtt/architecture.md).

## Prepare for Production

Bind credentials and permissions to the device, agent, or application identity. Keep provider secrets in the backend and grant only the MQTT topics and tools the workflow needs. Validate model-generated tool arguments and require appropriate approval before sensitive actions.

Set timeouts, concurrency, and cost limits at the application/provider boundary. Record input/output correlation without logging secrets or unnecessary payload data. Verify a successful result, a denied operation, and a provider or device failure before expanding the rollout. See [security tasks](../../guides/access-control/security-checklist.md) and [tenant isolation](../../guides/multi-tenancy/namespace-overview.md).
