---
description: "EMQXコネクター、シンク、およびルールを使用してMQTTペイロードをHTTPエンドポイントに送信し、受信したリクエストを検証します。"
---

# MQTTメッセージをHTTPエンドポイントに送信する

MQTTペイロードをHTTPサービスにポストするルールを作成します。受信サービスでメッセージのイベントIDを確認して配信を検証します。

**動作確認済み環境:** EMQX Enterprise 6.3.1、MQTTX CLI 1.13.0、macOS ARM64のDockerホスト上のPython 3.13.7。コネクター、シンク、ルールはダッシュボードで作成し、HTTPエンドポイントで2つの異なるメッセージを受信しました。

カスタムルールSQLを使わずにシンプルなメッセージ／イベント転送を行う場合は、[Webhookワークフロー](webhook.md)を利用してください。

## はじめに

Linuxコンテナを実行できるDocker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、およびEMQXダッシュボードへのアクセスが必要です。`mqttx --version`でクライアントのインストールを確認してください。このラボではJSONペイロードと使い捨てのHTTP受信サービスを使用します。実際のサービスを使う場合は、その到達可能なURL、認証要件、およびHTTPS設定を使用してください。

すでに別の統合チュートリアルで`docs-di-lab`と`docs-di-emqx`を作成している場合は、それらを引き続き使用し、**受信サービスの起動**に進んでください。

[クイックスタート](../../get-started/quick-start.md)から続けていて`emqx-quickstart`がまだ動作中の場合は、ポート`1883`と`18083`を解放するために先に停止してください：

```bash
docker stop emqx-quickstart
```

停止してもMQTTレッスンのデータや認証設定は保持されます。このチュートリアルでは独立したブローカーと設定を使います。ラボ終了後にクイックスタートを再起動できます。他のサービスがこれらのポートを使用している場合は、続行前に競合を解決してください。

新規統合ラボを実行するには、以下をコンピューターで実行します：

```bash
docker network create docs-di-lab
docker run -d --name docs-di-emqx --network docs-di-lab --hostname docs-di.emqx.local -e EMQX_NODE_NAME=emqx@docs-di.emqx.local -e EMQX_SECURITY_PROFILE=legacy -p 127.0.0.1:1883:1883 -p 127.0.0.1:18083:18083 emqx/emqx-enterprise:6.3.1
docker exec docs-di-emqx emqx ctl status
```

**is started**が表示されるまで待ちます。[ダッシュボード](http://127.0.0.1:18083)を開き、新規インスタンスの場合は`admin` / `public`でサインインし、パスワード変更を求められたら変更してください。`legacy`プロファイルは匿名MQTT接続を許可します。このラボはローカル評価用です。

<a id="1-start-a-receiving-service"></a>

## 受信サービスの起動

以下を新しいディレクトリに`http_receiver.py`として保存してください：

```python
import json
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer


class Receiver(BaseHTTPRequestHandler):
    def do_POST(self):
        body = self.rfile.read(int(self.headers.get("Content-Length", "0")))
        try:
            message = json.loads(body)
        except (UnicodeDecodeError, json.JSONDecodeError):
            self.send_error(400, "Expected JSON")
            return
        print(json.dumps({"path": self.path, "body": message}), flush=True)
        self.send_response(200)
        self.send_header("Content-Type", "application/json")
        self.end_headers()
        self.wfile.write(b'{"received":true}')


ThreadingHTTPServer(("0.0.0.0", 8080), Receiver).serve_forever()
```

そのディレクトリから受信サービスを起動します。サードパーティのPythonパッケージは不要です：

```bash
docker run -d --name docs-di-http --network docs-di-lab --network-alias http-receiver -v "$PWD/http_receiver.py:/app/http_receiver.py:ro" python:3.13.7-alpine python /app/http_receiver.py
```

このサーバーはコンテナ内で待ち受けます。ポートはホストに公開されていません。EMQXは共有Dockerネットワーク経由でアクセスします。この受信サービスは検証用にリクエストを出力し、プロダクション用のアプリケーションサーバーではありません。

<a id="2-create-the-http-connector"></a>

## HTTPコネクターの作成

1. **Integration -> Connectors**を開きます。コネクターが空の場合は**HTTP Server**カードを選択します。既存のコネクターがある場合は**Create -> HTTP Server -> Next**を選択し、以下を設定します：

   | 設定項目 | 値 |
   | --- | --- |
   | Connector Name | `docs_http` |
   | URL | `http://http-receiver:8080` |
   | Header | `content-type: application/json` |
   | OAuth2 Client Credentials | このラボではオフ |
   | Enable TLS | このラボではオフ |

2. **Test Connectivity**を選択して成功を確認し、**Create**を選択します。**Created Successfully**ダイアログで**Back to Connector List**を選択し、`docs_http`が接続済みであることを確認して続行します。

別の環境では、URLを各EMQXノードから到達可能なアドレスに置き換えてください。コネクターURLの`localhost`はEMQXノードまたはコンテナを指し、あなたのコンピューターや別のコンテナではありません。

<a id="3-create-the-rule-and-sink"></a>

## ルールとシンクの作成

1. **Integration -> Rules -> Create**を開き、**ID**に`docs_http_rule`を設定し、SQLを以下に置き換えます：

   ```sql
   SELECT payload
   FROM "docs/http"
   ```

2. **Add Action**を選択し、**Type of Action**を**HTTP Server**に設定、**Action**は**Create Action**のままにします。新しいシンクを以下のように設定します：

   | 設定項目 | 値 |
   | --- | --- |
   | Name | `docs_http_sink` |
   | Connectors | `docs_http` |
   | URL Path | `/messages` |
   | Method | `POST` |
   | Body | `${payload}` |
   | Header | `content-type: application/json` |

3. アクションフォームで**Create**を選択します。フォームが閉じて`docs_http_sink`が**Action Outputs**に追加されます。リストにあることを確認し、メインのルールページで**Save**を選択します。

   最終的なURLは`http://http-receiver:8080/messages`です。`${payload}`は選択されたMQTTペイロードをリクエストボディとして送信します。この受信サービスはペイロードが有効なJSONであることを要求します。

<a id="4-publish-and-verify-receipt"></a>

## パブリッシュと受信確認

1. コンピューターで以下を実行します：

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-integration-pub -t docs/http -m '{"event_id":"http-001","temperature":21.5}'
   docker logs docs-di-http
   ```

   パスとイベントIDが一致する受信リクエストを探します：

   ```json
   {"path":"/messages","body":{"event_id":"http-001","temperature":21.5}}
   ```

2. 2つ目のペイロードをパブリッシュし、以前のログと区別します：

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-integration-pub -t docs/http -m '{"event_id":"http-002","temperature":21.5}'
   docker logs docs-di-http
   ```

   `http-002`と`21.5`を含む新しい`/messages`リクエストを探します。非同期配信のため数秒待ち、必要に応じてログコマンドを繰り返してください。ダッシュボードで`docs_http_rule`を開き、マッチしたアクション数と成功したアクション数を確認できます。これらのカウンターは中間チェックポイントであり、受信サービスのリクエストがこのフローを確認します。このラボではHTTP `200`は受信サービスがJSONを解析し出力したことを意味し、別の業務システムでのコミットを示すものではありません。

## リクエストが届かない場合

EMQX 6.3.3以降、HTTP 502および504レスポンスや一時的なDNS解決失敗は回復可能で、アクションバッファによって再試行されます。非同期クエリモードでは、バッファが`resume_interval`と`request_ttl`を使って回復可能なHTTPレスポンスの再試行を制御します。OAuth2クライアントクレデンシャル使用時は、HTTP 401でトークンリフレッシュと1回の再試行が行われ、設定されたHTTP再試行予算はリセットされません。

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | 受信コンテナ、DNS／ネットワーク到達性、URL、ポート、認証、TLS設定 |
| 接続済みだがリクエストがない | ルールの有効状態と正確なトピック`docs/http`、シンクのバインディングおよび失敗／キューイングカウンター |
| この受信サービスからHTTP 400 | MQTTペイロードはJSONである必要があります。`${payload}`を二重引用符で囲まないでください。 |
| 実際のサービスからHTTP 401/403 | 必要なヘッダー／トークンスコープ、ターゲットが設定認証方式を受け入れているか |
| 重複リクエストやタイムアウト | ターゲットのレイテンシ、リクエストTTL、再試行動作。ターゲット側で重複排除が必要ならアプリケーションイベントIDを使う |

## ルール結果からリクエストを構築する

コネクターURLでスキーム、ホスト、ポートを設定します。ルール結果ごとにEMQXはURLパスのプレースホルダーをレンダリングし、コネクターのパスとシンクの**URL Path**を結合します。ヘッダー名と値、シンクの**Body**もレンダリングされます。アクションヘッダーは同名のコネクターヘッダーを上書きします。

例えば、クライアントIDでリクエストをルーティングするサービスにメッセージを転送するには、ルールで以下のテンプレートフィールドを選択します：

```sql
SELECT clientid, qos, timestamp,
       json_encode(clientid) AS clientid_json,
       json_encode(topic) AS topic_json,
       json_encode(payload) AS payload_json
FROM "t/#"
```

そのサービス向けの設定例：

| シンク項目 | 例 |
| --- | --- |
| URL Path | `/devices/${clientid}/messages` |
| Headers | `content-type: application/json` と `x-mqtt-client: ${clientid}` |
| Body | 以下のJSONテンプレート |

```json
{
  "topic": ${topic_json},
  "payload": ${payload_json},
  "clientid": ${clientid_json},
  "qos": ${qos},
  "timestamp": ${timestamp}
}
```

この例ではMQTTペイロードをJSON文字列として含めています。URLパスで安全なクライアントIDを使用してください。ルールはJSONボディの文字列値を事前にエンコードします。ローカル受信サービスでテストする場合は、前述の固定パスとボディを維持してください。

## OAuth2でリクエストを保護する

HTTPコネクターはEMQX 6.0.4以降でOAuth2クライアントクレデンシャルをサポートします。EMQXはトークンを取得・更新し、ターゲットリクエストに`Authorization: Bearer <access_token>`を追加します。

コネクターで**OAuth2 Client Credentials**を有効にします：

| 設定項目 | 内容 |
| --- | --- |
| Token Endpoint | ユーザー情報なしの必須HTTP(S)トークンURL。認証情報の送信にはHTTPSを使用してください。 |
| Client ID / Client Secret | 認可サーバーからEMQXに発行されたクレデンシャル。 |
| Scope | 認可サーバーに要求するオプションのスコープ。 |
| Token Request Timeout | トークンリクエストのタイムアウト。デフォルトは5秒。 |
| Enable TLS | トークンエンドポイント用のTLS設定。ターゲットHTTPサーバーのTLS設定とは別。 |

EMQXは`application/x-www-form-urlencoded`コンテンツタイプでトークンエンドポイントにHTTP `POST`を送信します。エンドポイントは`grant_type=client_credentials`、`client_id`、`client_secret`、およびオプションの`scope`をフォームフィールドとして受け入れる必要があります。HTTP `200`で`access_token`を含むJSONを返す必要があります。含まれる場合、`token_type`は`Bearer`、`expires_in`は正の整数でなければなりません。トークンエンドポイントでのHTTP Basicヘッダーによるクライアント認証はこのフローではサポートされていません。

OAuth2を有効にした場合、コネクターやシンクに`Authorization`ヘッダーを追加しないでください。EMQXが生成するヘッダーと競合します。トークン取得に失敗するとコネクターのヘルスチェックは`disconnected`を報告します。

設定ファイルでデプロイする場合は、HTTPコネクターの`url`、`headers`、`ssl`と並んで以下の`oauth2`ブロックを追加します。トークンURLとクライアントクレデンシャルは環境に合わせて置き換えてください。ネストされた`ssl`ブロックはトークンエンドポイントに適用されます。

```hocon
oauth2 {
    enable = true
    grant_type = client_credentials
    token_endpoint = "https://auth.example.com/oauth/token"
    client_id = "emqx-client"
    client_secret = "emqx-client-secret"
    scope = "messages.write"
    timeout = 5s
    ssl {
        enable = true
    }
}
```

## クリーンアップ

作成したリソースのみ削除してください。このページを共有ラボの準備だけに使った場合は、以下のHTTP固有の手順はスキップして構いません。

ダッシュボードで`docs_http_rule`、次に`docs_http_sink`、最後に未使用の`docs_http`コネクターを削除します。このチュートリアルの受信サービスを停止・削除します：

```bash
docker stop docs-di-http
docker rm docs-di-http
```

[PostgreSQL](data-bridge-pgsql.md)や[Kafka](data-bridge-kafka.md)の統合チュートリアルを続ける場合は`docs-di-emqx`と`docs-di-lab`を保持してください。すべての統合チュートリアルが終了したら、それぞれのチュートリアルのクリーンアップ手順で宛先コンテナを削除し、共有ラボを削除します。以下のコマンドはラボブローカーのデータを削除します：

```bash
docker stop docs-di-emqx
docker rm -v docs-di-emqx
docker network rm docs-di-lab
```

先にクイックスタートを停止していた場合は、ラボでポート`1883`と`18083`が解放された後に再開してください：

```bash
docker start emqx-quickstart
```

このチュートリアル用に作成した`http_receiver.py`ファイルは不要になったら削除して構いません。

## 次のステップ

- [PostgreSQLにメッセージを保存](data-bridge-pgsql.md)し、続けて[Kafkaにメッセージを送信](data-bridge-kafka.md)、[KafkaメッセージをMQTTで受信](data-bridge-kafka-receive.md)します。統合ラボをチュートリアル間で再利用可能です。
- [他の統合を選択](data-bridges.md)します。
- [ルール出力のフィルターと変換](rule-get-started.md)を学びます。
- [再試行、バッファリング、フォールバックアクションを理解](delivery.md)します。
- [Webhookでイベントを転送](webhook.md)します。
