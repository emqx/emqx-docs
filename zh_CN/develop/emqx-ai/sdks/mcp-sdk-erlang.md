---
title: Erlang SDK
---

<span id="erlang-sdk"></span>

# 使用 Erlang 开发 MCP 客户端和服务器

本示例通过回调模块实现 MCP 服务器和客户端。服务器提供加法和乘法工具，客户端通过 MQTT 获取工具列表并调用工具。

## 前提条件

示例使用 [`emqx/mcp-mqtt-erl`](https://github.com/emqx/mcp-mqtt-erl/tree/7ac8c7ecce9884b1950c96c1f65565092769efbc)（提交 `7ac8c7e`），依赖 `emqtt` 1.14.4。SDK 使用 Erlang/OTP 的[内置 JSON 模块](https://www.erlang.org/doc/apps/stdlib/json.html)，请安装 Erlang/OTP 27 或更高版本和兼容的 rebar3。

<span id="示例"></span>

## 准备项目

在隔离的测试环境中启动支持 MQTT 5 的 EMQX。示例从运行 Erlang 的主机连接到 `127.0.0.1:1883`，请根据实际部署修改地址和端口。

```bash
git clone https://github.com/emqx/mcp-mqtt-erl.git
cd mcp-mqtt-erl
git checkout 7ac8c7ecce9884b1950c96c1f65565092769efbc
```

`mqtt_options` 中的连接选项会传给 `emqtt`。请按需配置认证和 TLS，授予[服务发现和 RPC 所需的主题权限](../mcp-over-mqtt/specification.md#主题约定)。同时运行多个实例时，请使用不同的客户端 ID。

<span id="创建一个简单的-mcp-服务器"></span>

## 实现服务器回调

将以下模块保存为 `src/docs_mcp_server.erl`。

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

`server_name/0` 返回客户端用于发现服务的名称。`server_id/2` 根据配置的前缀和实例序号生成实例 ID。`initialize/2` 为每个客户端创建会话状态，工具回调返回操作结果和更新后的状态。

例如，可以将初始化参数中的 `client_info`、`client_capabilities` 和 `mcp_client_id` 保存在会话状态中。

本示例只声明工具能力。如需支持资源，请先实现 `list_resources/1` 和 `read_resource/2` 等资源回调，再声明相应能力。`server_meta/0` 可以提供应用元数据。即使在其中列出了角色名称，应用仍需自行检查权限。

<span id="创建一个简单的-mcp-客户端"></span>

## 实现客户端回调

将以下模块保存为 `src/docs_mcp_client.erl`。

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

初始化时，客户端会发送身份信息和支持的能力。`received_non_mcp_message/3` 直接返回原有状态。如需处理其他 MQTT 消息，请仅处理应用预期接收的消息。

编译项目并启动 Erlang Shell。本示例使用 TCP，无需编译可选的 QUIC 依赖。

```bash
export BUILD_WITHOUT_QUIC=1
rebar3 compile
rebar3 shell
```

## 启动并验证

在 Erlang Shell 中启动服务器和客户端。`server_name_filter` 用于筛选需要发现的服务。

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

等待服务发现和初始化完成，查看已发现的服务名称，再请求工具列表。

```erlang
mcp_mqtt_erl_client:get_server_names(Client).
mcp_mqtt_erl_client:send_request(Client, <<"docs/erlang-calculator">>, #{
    id => 2, method => <<"tools/list">>, params => #{}
}).
```

服务列表应包含 `docs/erlang-calculator`，工具列表应包含 `add` 和 `multiply`。客户端发现服务时可能尚未完成初始化。如果提示未初始化，请等待初始化完成后再重试。

使用新的请求 ID 调用 `add`。

```erlang
mcp_mqtt_erl_client:send_request(Client, <<"docs/erlang-calculator">>, #{
    id => 3, method => <<"tools/call">>,
    params => #{name => <<"add">>, arguments => #{a => 1, b => 2}}
}).
```

确认返回的文本内容为 `3`。再使用新的请求 ID 调用 `multiply`，将参数改为 `a => 3, b => 4`，确认返回 `12`。在收到响应前，请勿重复使用同一请求 ID。

本示例的 Erlang 服务器仅支持 MCP 协议版本 `2025-03-26` 和 `2024-11-05`。[Python 测试客户端](./mcp-sdk-python.md#调用其他-sdk-服务器的工具)请求的版本为 `2025-11-25`，因此服务器会拒绝初始化请求并返回 `Unsupported protocol version`。请使用上面的 Erlang 客户端验证本示例。

## 停止示例并排查问题

在 Erlang Shell 中停止客户端和服务器进程。

```erlang
mcp_mqtt_erl_client:stop(Client).
mcp_mqtt_erl_server:stop(Server).
```

如果提示 `json` 函数未定义，请检查 OTP 版本。如果无法发现服务，请核对服务名称过滤器和 MQTT 权限。如果客户端已连接但 RPC 调用失败，请检查初始化结果、服务器声明的能力和回调返回的错误。仅启动进程无法确认工具调用成功。
