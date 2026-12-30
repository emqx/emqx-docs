---
title: Erlang SDK
---

<span id="erlang-sdk"></span>

# Build an MCP Client and Server in Erlang

Implement a two-tool MCP server and a client callback module, then list and call the tools over MQTT.

## Prerequisites

This example uses [`emqx/mcp-mqtt-erl`](https://github.com/emqx/mcp-mqtt-erl/tree/7ac8c7ecce9884b1950c96c1f65565092769efbc) at commit `7ac8c7e`. Its pinned MQTT dependency is `emqtt` 1.14.4. Install Erlang/OTP 27 or later and a compatible version of rebar3. The SDK requires OTP's [built-in JSON module](https://www.erlang.org/doc/apps/stdlib/json.html).

<span id="example"></span>

## Prepare the Project

Use a private MQTT 5 test broker. The shell examples connect to `127.0.0.1:1883` from the Erlang host; change the address and port for your deployment.

```bash
git clone https://github.com/emqx/mcp-mqtt-erl.git
cd mcp-mqtt-erl
git checkout 7ac8c7ecce9884b1950c96c1f65565092769efbc
```

The SDK's MQTT options are passed to `emqtt`. Add the authentication and TLS options required by your broker, and grant the relevant [MCP discovery and RPC permissions](../mcp-over-mqtt/specification.md#topic-contract). Use different client IDs for concurrent copies.

<span id="create-a-simple-mcp-server"></span>

## Implement the Server Callbacks

Save this complete module as `src/docs_mcp_server.erl`:

```erlang
-module(docs_mcp_server).
-behaviour(mcp_mqtt_erl_server_session).
-export([server_name/0, server_id/2, server_version/0,
         server_capabilities/0, server_instructions/0, server_meta/0,
         initialize/2, list_tools/1, call_tool/3]).
server_name() -> <<"docs/erlang-calculator">>.
server_id(Prefix, Idx) -> <<Prefix/binary, "-", (integer_to_binary(Idx))/binary>>.
server_version() -> <<"1.0.0">>.
server_capabilities() -> #{tools => #{}}.
server_instructions() -> <<"Use add or multiply with integer a and b.">>.
server_meta() -> #{}.
initialize(_ServerId, _ClientParams) -> {ok, #{}}.
list_tools(State) ->
    Schema = #{type => <<"object">>,
               properties => #{a => #{type => <<"integer">>},
                               b => #{type => <<"integer">>}},
               required => [<<"a">>, <<"b">>]},
    {ok, [#{name => Name, description => Name, inputSchema => Schema}
          || Name <- [<<"add">>, <<"multiply">>]], State}.
call_tool(Name, #{<<"a">> := A, <<"b">> := B}, State)
  when is_integer(A), is_integer(B),
       (Name =:= <<"add">> orelse Name =:= <<"multiply">>) ->
    Result = case Name of <<"add">> -> A + B; <<"multiply">> -> A * B end,
    {ok, #{type => text, text => integer_to_binary(Result)}, State};
call_tool(_Name, _Args, _State) ->
    {error, #{code => -32602, message => <<"Unknown tool or invalid integer arguments">>}}.
```

`server_name/0` is the discovery name. `server_id/2` creates the instance ID from a configured prefix and index. `initialize/2` returns per-client session state; tool callbacks return the updated state with their result.

For example, you can keep `client_info`, `client_capabilities`, and `mcp_client_id` from the initialization parameters in the session state.

This example advertises only tools. Add resource capabilities only when you also implement the resource callbacks, such as `list_resources/1` and `read_resource/2`. `server_meta/0` can describe application metadata, but listing role names there does not implement authorization.

<span id="create-a-simple-mcp-client"></span>

## Implement the Client Callbacks

Save `src/docs_mcp_client.erl`:

```erlang
-module(docs_mcp_client).
-behaviour(mcp_mqtt_erl_client_session).
-export([client_name/0, client_version/0, client_capabilities/0,
         received_non_mcp_message/3]).
client_name() -> <<"docs-erlang-client">>.
client_version() -> <<"1.0.0">>.
client_capabilities() -> #{}.
received_non_mcp_message(_MqttClient, _Message, State) -> State.
```

The client identity and capabilities are sent during MCP initialization. The non-MCP-message callback preserves application state; add handling there only for messages your application expects.

Build the project and open the Erlang shell. This TCP example can skip the optional QUIC dependency.

```bash
export BUILD_WITHOUT_QUIC=1
rebar3 compile
rebar3 shell
```

## Start Both Sides and Verify

Start the server and client in the Erlang shell. The `server_name_filter` option limits which services the client discovers.

```erlang
{ok, Server} = mcp_mqtt_erl_server:start_link(1, #{
    callback_mod => docs_mcp_server,
    broker_address => {"127.0.0.1", 1883},
    mqtt_options => #{clientid_prefix => <<"docs-erlang-server">>}
}).
{ok, Client} = mcp_mqtt_erl_client:start_link(#{
    callback_mod => docs_mcp_client,
    broker_address => {"127.0.0.1", 1883},
    server_name_filter => <<"docs/erlang-calculator">>,
    mqtt_options => #{clientid => <<"docs-erlang-client">>}
}).
```

Wait for discovery and initialization. Inspect the known server names, then request the tools:

```erlang
mcp_mqtt_erl_client:get_server_names(Client).
mcp_mqtt_erl_client:send_request(Client, <<"docs/erlang-calculator">>, #{
    id => 2, method => <<"tools/list">>, params => #{}
}).
```

The name list should contain `docs/erlang-calculator`, and the tools result should list `add` and `multiply`. Discovery can precede completed initialization; if the request reports not initialized, wait for the initialization event before retrying.

Call `add` with a distinct request ID:

```erlang
mcp_mqtt_erl_client:send_request(Client, <<"docs/erlang-calculator">>, #{
    id => 3, method => <<"tools/call">>,
    params => #{name => <<"add">>, arguments => #{a => 1, b => 2}}
}).
```

The successful MCP result must contain text `3`. Repeat with `multiply`, arguments `a => 3, b => 4`, and a new request ID; expect `12`. Do not reuse an ID while its request is pending.

This Erlang server accepts only MCP `2025-03-26` and `2024-11-05`. The [Python probe](./mcp-sdk-python.md#call-a-tool-on-another-sdk-server) requests `2025-11-25`, so the server rejects initialization with `Unsupported protocol version`. Use the Erlang client above to verify this example.

## Stop and Troubleshoot

Stop the example processes in the Erlang shell:

```erlang
mcp_mqtt_erl_client:stop(Client).
mcp_mqtt_erl_server:stop(Server).
```

For an undefined `json` function, check OTP compatibility. For discovery failures, check the exact server filter and MQTT permissions. For a connected client whose RPC fails, inspect initialization, advertised capabilities and the callback error result. A process starting successfully does not prove a tool call succeeded.
