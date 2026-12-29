---
title: Voice-Controlled Hardware Scenarios
---

<span id="voice-controlled-hardware-scenarios"></span>

# Design Voice Control for Devices

Let a user request an operation by voice, execute an MCP tool on the selected device, and report the result. Start with a simulated light or another reversible operation before connecting physical equipment.

This scenario uses a custom application agent with Volcengine CustomLLM and MCP over MQTT. Device tools and execution policy are application code; EMQX supplies MQTT transport.

<span id="flow-diagram"></span>

## Trace the Command and Its Result

![Voice-controlled hardware flow](./voice-control-hardware.png)

| Component | Responsibility |
| --- | --- |
| RTC, ASR, and TTS | Carry audio, recognize speech, and speak the response |
| Agent acting as MCP client | Resolve the device, select a tool, validate arguments, and interpret its result |
| EMQX | Route authenticated MQTT traffic under configured topic permissions |
| Device acting as MCP server | Expose tools, validate and execute the operation, and return its outcome. |

<span id="core-capabilities"></span><span id="mcp-tool-invocation"></span><span id="parallel-processing"></span><span id="technical-highlights"></span>

## Define the Execution Boundary

1. Bind the application session to the devices the user may operate. A device ID supplied in a prompt or tool argument is routing data, not authorization.
2. Expose narrowly defined tools with input ranges and explicit results. Keep device-side permission checks independent of model instructions.
3. Distinguish an accepted request, a completed operation, and a state readback. Report success only at the checkpoint your application can observe.
4. Use operation IDs or another application deduplication mechanism for actions that must not run twice. MQTT QoS alone does not make a physical action exactly once.
5. Define timeouts and partial failure behavior. Check device state before retrying an operation whose first result was lost.

The agent can acknowledge a request while execution proceeds. Say “I am turning on the light” during processing; reserve “the light is on” for the tool result or state readback. Parallel speech and execution do not prove that the operation succeeded.

<span id="typical-scenarios"></span><span id="smart-home-—-whole-home-voice-control"></span><span id="in-vehicle-systems-—-safe-interaction-while-driving"></span><span id="medical-assistance-—-voice-control-in-operating-rooms"></span><span id="industrial-production-—-hands-free-operation"></span><span id="applicable-devices"></span>

## Match the Design to the Application

| Application | Example | Additional Controls to Design |
| --- | --- | --- |
| Smart home | Change brightness or run a named scene | Per-device permissions, allowed ranges, partial-scene results |
| In-vehicle system | Adjust an allowed comfort setting | Vehicle state constraints and controls enforced outside the model |
| Medical equipment | Request a permitted display or lighting change | Device-specific validation, operator confirmation, and applicable approval process |
| Industrial terminal | Read parameters or request an operation. | Existing interlocks, authorization, and explicit execution/readback checks |
| Companion or conference device | Adjust volume, expression, or camera | Session ownership, media permission, and camera-state feedback |

These are architecture examples, not certifications or claims that the demo is suitable for safety-critical control. Existing equipment controls remain responsible for permitted actions.

## Verify the Workflow

Use the [companion demo](../quick-start.md) to test a permitted operation on a simulated device. In your own application, verify the following controls and failure cases:

- A permitted command changes the intended device's state and the result reaches the agent.
- A rejected or out-of-range command leaves state unchanged and returns a useful error.
- An offline device produces a bounded failure rather than a success announcement.
- Repeating or timing out a command follows the application's retry policy.
- Changing the prompt or routing parameters alone cannot grant control of another device without authorization.

For MCP transport and bridge boundaries, continue with [MCP Bridge](../../../mcp-bridge/quick-start.md). For the inverse direction, see [device-triggered announcements](device-triggered-voice.md).
