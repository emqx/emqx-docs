<span id="llm-based-mqtt-data-processing"></span>

# Choose an LLM Processing Node

Use an LLM node to turn selected MQTT message content into text, such as a summary, classification, or explanation. Start with a low-volume test topic and confirm the returned text at the destination.

For deterministic calculations, validation, or routing, use [Rule SQL](../data-integration/rule-sql-syntax.md). For agents discovering and invoking tools, use [MCP over MQTT](../emqx-ai/mcp-over-mqtt/overview.md).

Flow Designer has supported LLM processing since EMQX 5.10.0. The available APIs depend on your EMQX version and provider.

<span id="supported-llm-providers"></span><span id="quick-start"></span>

## Select an API and Provider

| Your Service | Starting Point | API Used in EMQX 6.3.4 |
|---|---|---|
| OpenAI | [Summarize sensor readings](openai-node-quick-start.md) | The Flow Designer OpenAI node creates an `openai_response` profile and calls `/responses` |
| Anthropic | [Process readings with Claude](anthropic-node-quick-start.md) | `anthropic`, calling `/messages` |
| Google Gemini | [Route an analysis to the publishing client](gemini-node-quick-start.md) | `openai`, calling Gemini's OpenAI-compatible `/chat/completions` endpoint |
| Another OpenAI-compatible service | [Provider and profile reference](llm-processing-reference.md#provider-types-and-endpoints) | Match its actual Responses or Chat Completions support; a compatible brand label alone is insufficient. |

Select a model that your provider account can access and that supports the selected API. The Dashboard can fall back to a bundled model list when discovery fails. A model appearing in that list is not proof that it remains available or that your key can use it.

<span id="feature-overview"></span><span id="key-concepts"></span><span id="how-it-works"></span>

## Plan the Data Path

```mermaid
graph LR
  A[MQTT Message] --> B[Flow Designer Node]
  B --> C["Rule SQL (ai_completion)"]
  C --> D[LLM API]
  D --> E[LLM Response]
  E --> F[Downstream Node]
```

A named provider holds the endpoint and credentials. A completion profile selects that provider, model, and prompt. The flow calls the `ai_completion` Rule SQL function and assigns the returned text to an alias such as `summary`. A Republish node, database action, or another supported sink can consume it.

The LLM call runs during rule evaluation. Its latency and provider limits affect processing, so avoid sending every message in a high-throughput stream to it without a measured capacity plan. Filter or aggregate data before the model call where your application allows it.

<span id="configure-llm-based-processing-nodes"></span>

## Configure a Processing Node

In [Flow Designer](./introduction.md), drag the node from **Processing**, connect it to **Messages** or **Data Processing**, and select an input such as `event`, `id`, `clientid`, `username`, or `payload`. Configure the [node fields](llm-processing-reference.md#configure-the-node-fields) and save the node.

<span id="configure-an-openai-node"></span>

### OpenAI

Use a Responses model and set the output alias to `summary`. [Configure the OpenAI node](./openai-node-quick-start.md).

<span id="configure-an-anthropic-node"></span>

### Anthropic

Set Max Tokens and the Anthropic API version separately from the model ID. [Configure the Anthropic node](./anthropic-node-quick-start.md).

<span id="configure-a-gemini-node"></span>

### Gemini

Use the OpenAI-compatible base URL and preserve `clientid` for per-client replies. [Configure the Gemini node](./gemini-node-quick-start.md).

## Define Acceptance before Enabling Traffic

- Send only fields that the provider is allowed to receive. Prompts, input, and output can also appear in debug logs or traces.
- Treat the output as generated text. Validate it before using it for machine actions, billing, or equipment protection.
- Preserve identifiers outside the model response so you can correlate an output to its input.
- Test a provider failure. Common HTTP/transport errors produce an empty completion string; an ordinary successful SQL evaluation can therefore contain no useful result.
- Monitor provider errors, elapsed time, and destination receipts. Use a nonempty-result filter and an application policy for missing or rejected results.

Use the [LLM processing reference](llm-processing-reference.md) for defaults, API types, SQL signatures, and failure behavior.

<span id="more-information"></span>

[Introducing LLM integration in EMQX 5.10](https://www.emqx.com/en/blog/introducing-llm-integration-in-emqx-5-10)
