---
title: Erlang SDK
---

<span id="erlang-sdk"></span>

# Erlang で MCP クライアントとサーバーを構築する

2 つのツールを提供する MCP サーバーとクライアントのコールバックモジュールを実装し、MQTT 経由でツール一覧を取得してツールを呼び出します。

この例では [`emqx/mcp-mqtt-erl`](https://github.com/emqx/mcp-mqtt-erl/tree/7ac8c7ecce9884b1950c96c1f65565092769efbc) のコミット `7ac8c7e` を使用します。MQTT の依存関係は `emqtt` 1.14.4 に固定されています。SDK が OTP の[組み込み JSON モジュール](https://www.erlang.org/doc/apps/stdlib/json.html)を使用するため、Erlang/OTP 27 以降と、それに対応する rebar3 をインストールしてください。

<span id="example"></span>

## プロジェクトの準備

非公開の MQTT 5 テストブローカーを使用します。シェルの例では Erlang ホストから `127.0.0.1:1883` に接続します。使用する環境に合わせてアドレスとポートを変更してください。

```bash
git clone https://github.com/emqx/mcp-mqtt-erl.git
cd mcp-mqtt-erl
git checkout 7ac8c7ecce9884b1950c96c1f65565092769efbc
```

SDK の MQTT オプションは `emqtt` に渡されます。ブローカーが要求する認証と TLS のオプションを追加し、必要な [MCP の検出と RPC の権限](../mcp-over-mqtt/specification.md#topic-contract)を付与します。複数のプロセスを同時に実行する場合は異なるクライアント ID を使用します。

<span id="create-a-simple-mcp-server"></span><span id="シンプルな-mcp-サーバーの作成"></span>

## サーバーコールバックの実装

次のモジュール全体を `src/docs_mcp_server.erl` として保存します。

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

`server_name/0` は検出用の名前です。`server_id/2` は設定されたプレフィックスとインデックスからインスタンス ID を生成します。`initialize/2` はクライアントごとのセッション状態を返し、ツールのコールバックは結果とともに更新後の状態を返します。

たとえば、初期化パラメータの `client_info`、`client_capabilities`、`mcp_client_id` をセッション状態に保持できます。

この例ではツールのみを通知します。リソース機能を追加する場合は、`list_resources/1` や `read_resource/2` などのリソース用コールバックも実装してください。`server_meta/0` にはアプリケーションのメタデータを記述できますが、ロール名を列挙するだけでは認可は行われません。

<span id="create-a-simple-mcp-client"></span><span id="シンプルな-mcp-クライアントの作成"></span>

## クライアントコールバックの実装

次のコードを `src/docs_mcp_client.erl` として保存します。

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

クライアントの識別情報と機能は MCP の初期化時に送信されます。MCP 以外のメッセージ用のコールバックはアプリケーションの状態を保持します。ここにはアプリケーションが想定するメッセージの処理のみを追加してください。

プロジェクトをビルドして Erlang シェルを開きます。この TCP の例では、オプションの QUIC 依存関係を省略できます。

```bash
export BUILD_WITHOUT_QUIC=1
rebar3 compile
rebar3 shell
```

<span id="start-both-sides-and-verify"></span>

## サーバーとクライアントの起動と確認

Erlang シェルでサーバーとクライアントを起動します。`server_name_filter` オプションはクライアントが検出するサービスを制限します。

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

検出と初期化を待ちます。認識されたサーバー名を確認してから、ツール一覧を要求します。

```erlang
mcp_mqtt_erl_client:get_server_names(Client).
mcp_mqtt_erl_client:send_request(Client, <<"docs/erlang-calculator">>, #{
    id => 2, method => <<"tools/list">>, params => #{}
}).
```

名前の一覧に `docs/erlang-calculator`、ツール一覧に `add` と `multiply` が含まれることを確認します。初期化が完了する前に検出されることがあります。リクエストに対して未初期化と報告された場合は、初期化イベントを待って再試行します。

一意のリクエスト ID で `add` を呼び出します。

```erlang
mcp_mqtt_erl_client:send_request(Client, <<"docs/erlang-calculator">>, #{
    id => 3, method => <<"tools/call">>,
    params => #{name => <<"add">>, arguments => #{a => 1, b => 2}}
}).
```

成功した MCP の結果にはテキスト `3` が含まれている必要があります。次に `multiply` を引数 `a => 3, b => 4` と新しいリクエスト ID で呼び出し、`12` が返されることを確認します。処理中のリクエストの ID は再利用しないでください。

この Erlang サーバーが受け付ける MCP バージョンは `2025-03-26` と `2024-11-05` のみです。[Python のプローブ](./mcp-sdk-python.md#call-a-tool-on-another-sdk-server)は `2025-11-25` を要求するため、サーバーは `Unsupported protocol version` で初期化を拒否します。この例の確認には上記の Erlang クライアントを使用してください。

## 停止とトラブルシューティング

Erlang シェルでサンプルのプロセスを停止します。

```erlang
mcp_mqtt_erl_client:stop(Client).
mcp_mqtt_erl_server:stop(Server).
```

`json` 関数が未定義の場合は OTP の互換性を確認します。検出に失敗する場合はサーバーフィルターの正確な値と MQTT 権限を確認します。クライアントが接続済みでも RPC が失敗する場合は、初期化、通知された機能、コールバックのエラー結果を調べます。プロセスが正常に起動してもツール呼び出しの成功は確認できません。
