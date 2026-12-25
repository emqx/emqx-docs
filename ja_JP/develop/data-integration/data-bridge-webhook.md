---
description: "EMQX のコネクター、Sink、ルールを使用して MQTT ペイロードを HTTP エンドポイントに送信し、受信したリクエストを検証します。"
---

# MQTT メッセージを HTTP エンドポイントに送信する

MQTT ペイロードを HTTP サービスに POST するルールを作成します。受信サービスでメッセージのイベント ID を確認して配信を検証します。

**テスト環境:** macOS ARM64 の Docker ホスト上の EMQX Enterprise 6.3.1、MQTTX CLI 1.13.0、Python 3.13.7。コネクター、Sink、ルールはダッシュボードで作成し、HTTP エンドポイントで異なる 2 件のメッセージを受信しました。

カスタムルール SQL を使用せず単純にメッセージやイベントを転送する場合は、[Webhook のワークフロー](webhook.md)を使用してください。

<a id="before-you-begin"></a>

## 前提条件

Linux コンテナを実行する Docker、[MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation)、EMQX ダッシュボードへのアクセスが必要です。`mqttx --version` でクライアントのインストール状況を確認します。このテスト環境では JSON ペイロードと一時的な HTTP レシーバーを使用します。実際のサービスに接続する場合は、アクセス可能な URL、認証要件、HTTPS 設定に合わせてください。

データ統合の共有テスト環境では、Docker ネットワーク `emqx-integration-network` と EMQX コンテナ `emqx-integration` を使用します。このネットワーク上でコンテナがすでに稼働している場合は、そのまま[受信サービスを起動する](#start-a-receiving-service)に進んでください。それ以外の場合は、以下の手順で共有テスト環境を準備します。

[クイックスタート](../../get-started/quick-start.md)から続けて `emqx-quickstart` が稼働している場合は、ポート `1883` と `18083` を解放するために、先に停止します。

```bash
docker stop emqx-quickstart
```

停止してもデータと MQTT 入門レッスンの認証設定は保持されます。このチュートリアルでは独自の設定を持つ別のブローカーを使用します。共有テスト環境の使用を終えたら、クイックスタートを再起動できます。他のサービスがこれらのポートを使用している場合は、続行する前に競合を解消してください。

共有 Docker ネットワークがまだ存在しない場合にのみ、以下のコマンドで作成します。

```bash
docker network create emqx-integration-network
```

このネットワーク上に作成した `emqx-integration` コンテナが停止している場合は、新しいコンテナを作成せずに既存のコンテナを起動します。

```bash
docker start emqx-integration
```

`emqx-integration` コンテナが存在しない場合は、共有ネットワーク上に作成します。

```bash
docker run -d --name emqx-integration --network emqx-integration-network --hostname docs-di.emqx.local -e EMQX_NODE_NAME=emqx@docs-di.emqx.local -e EMQX_SECURITY_PROFILE=legacy -p 127.0.0.1:1883:1883 -p 127.0.0.1:18083:18083 emqx/emqx-enterprise:6.3.1
```

EMQX が起動したことを確認します。

```bash
docker exec emqx-integration emqx ctl status
```

**is started** が表示されるまで待ちます。[ダッシュボード](http://127.0.0.1:18083)を開きます。新しいインスタンスでは `admin` / `public` でログインし、要求されたらパスワードを変更してください。`legacy` プロファイルは匿名 MQTT 接続を受け入れます。このテスト環境はローカルでの評価専用です。

<a id="1-start-a-receiving-service"></a>

<a id="start-a-receiving-service"></a>

## 受信サービスを起動する

コンピューターの新しいディレクトリに以下を `http_receiver.py` として保存します。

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

そのディレクトリでレシーバーを起動します。サードパーティーの Python パッケージは不要です。

```bash
docker run -d --name docs-di-http --network emqx-integration-network --network-alias http-receiver -v "$PWD/http_receiver.py:/app/http_receiver.py:ro" python:3.13.7-alpine python /app/http_receiver.py
```

サーバーはコンテナ内でリッスンします。そのポートはホストに公開しておらず、EMQX は共有 Docker ネットワーク経由でアクセスします。このレシーバーは検証用にリクエストを出力するもので、本番用アプリケーションサーバーではありません。

<a id="2-create-the-http-connector"></a>

<a id="create-the-http-connector"></a>

## HTTP コネクターを作成する

1. **Integration -> Connectors** を開きます。コネクター一覧が空の場合は **HTTP Server** カードを選択します。既存のコネクターがある場合は **Create -> HTTP Server -> Next** を選択します。以下のように設定します。

   | 設定 | 値 |
   | --- | --- |
   | Connector Name | `docs_http` |
   | URL | `http://http-receiver:8080` |
   | Header | `content-type: application/json` |
   | OAuth2 Client Credentials | このテスト環境では無効 |
   | Enable TLS | このテスト環境では無効 |

2. **Test Connectivity** を選択して成功を確認し、**Create** を選択します。**Created Successfully** ダイアログで **Back to Connector List** を選択します。続行する前に `docs_http` が接続されていることを確認してください。

別の環境では、各 EMQX ノードからアクセス可能なアドレスに URL を置き換えてください。コネクター URL の `localhost` は EMQX ノードまたはコンテナ自身を指します。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールと Sink を作成する

1. **Integration -> Rules -> Create** を開きます。**ID** に `docs_http_rule` を設定し、SQL を以下に置き換えます。

   ```sql
   SELECT payload
   FROM "docs/http"
   ```

2. **Add Action** を選択します。**Type of Action** を **HTTP Server** に設定し、**Action** は **Create Action** のままにします。新しい Sink を以下のように設定します。

   | 設定 | 値 |
   | --- | --- |
   | Name | `docs_http_sink` |
   | Connectors | `docs_http` |
   | URL Path | `/messages` |
   | Method | `POST` |
   | Body | `${payload}` |
   | Header | `content-type: application/json` |

3. アクションフォームで **Create** を選択します。フォームが閉じ、**Action Outputs** に `docs_http_sink` が追加されます。一覧に表示されることを確認し、メインのルールページで **Save** を選択します。

   最終的な URL は `http://http-receiver:8080/messages` です。`${payload}` により、選択された MQTT ペイロードがリクエストボディとして送信されます。このレシーバーではペイロードが有効な JSON である必要があります。

<a id="4-publish-and-verify-receipt"></a>

<a id="publish-and-verify-receipt"></a>

## パブリッシュして受信を検証する

1. コンピューターで次を実行します。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-integration-pub -t docs/http -m '{"event_id":"http-001","temperature":21.5}'
   docker logs docs-di-http
   ```

   パスとイベント ID が一致する受信リクエストを探してください。

   ```json
   {"path":"/messages","body":{"event_id":"http-001","temperature":21.5}}
   ```

2. 新しい受信結果を以前のログと区別するため、2 件目のペイロードをパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i docs-integration-pub -t docs/http -m '{"event_id":"http-002","temperature":21.5}'
   docker logs docs-di-http
   ```

   `http-002` と `21.5` を含む新しい `/messages` リクエストを探してください。非同期配信のため数秒待ち、必要に応じてログコマンドを繰り返します。ダッシュボードで `docs_http_rule` を開き、マッチ件数とアクション成功件数を確認します。これらのカウンターは中間段階の確認となり、レシーバーで一致するリクエストを確認することでこのフローを検証できます。このテスト環境の HTTP `200` は、レシーバーが JSON を解析して出力したことを意味します。別のビジネスシステムでコミットされたことを示すものではありません。

<a id="if-the-request-does-not-arrive"></a>

## リクエストが届かない場合

EMQX 6.3.3 以降、HTTP 502 および 504 応答と一時的な DNS 名前解決の失敗は復旧可能であり、アクションのバッファで再試行できます。非同期クエリモードでは、バッファが `resume_interval` と `request_ttl` を使用して復旧可能な HTTP 応答の再試行を制御します。OAuth2 クライアントクレデンシャルを使用する場合、HTTP 401 によってトークンが更新され、設定済みの HTTP 再試行回数をリセットせずに 1 回再試行されます。

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | レシーバーのコンテナ、DNS・ネットワークの到達性、URL、ポート、認証、TLS。 |
| 接続済みだがリクエストが届かない | ルールの有効状態と正確なトピック `docs/http` を確認し、次に Sink の関連付けと失敗・キューのカウンターを確認します。 |
| このレシーバーから HTTP 400 が返る | MQTT ペイロードは JSON である必要があります。`${payload}` を別の引用符付き文字列で囲まずに使用します。 |
| 実際のサービスから HTTP 401/403 が返る | 必要なヘッダーやトークンスコープ、および設定した認証方式を対象サービスが受け入れるか。 |
| リクエストの重複またはタイムアウト | 対象システムの遅延、リクエスト TTL、再試行動作を確認します。対象システムで重複排除が必要な場合は、アプリケーションのイベント ID を使用してください。 |

<a id="build-requests-from-rule-results"></a>

## ルールの結果からリクエストを構築する

コネクター URL にスキーム、ホスト、ポートを設定します。各ルール結果について、EMQX は URL パスのプレースホルダーを展開し、コネクターのパスと Sink の **URL Path** を連結します。ヘッダーの名前と値、Sink の **Body** も展開します。アクションのヘッダーは、同名のコネクターヘッダーを上書きします。

たとえば、クライアント ID でリクエストをルーティングするサービスにメッセージを転送する場合、ルールでテンプレート用のフィールドを選択します。

```sql
SELECT clientid, qos, timestamp,
       json_encode(clientid) AS clientid_json,
       json_encode(topic) AS topic_json,
       json_encode(payload) AS payload_json
FROM "t/#"
```

そのサービスには以下の設定を使用します。

| Sink フィールド | 例 |
| --- | --- |
| URL Path | `/devices/${clientid}/messages` |
| Headers | `content-type: application/json` と `x-mqtt-client: ${clientid}` |
| Body | 以下の JSON テンプレート |

```json
{
  "topic": ${topic_json},
  "payload": ${payload_json},
  "clientid": ${clientid_json},
  "qos": ${qos},
  "timestamp": ${timestamp}
}
```

この例では、MQTT ペイロードを JSON 文字列として含めています。URL パスで安全に使用できるクライアント ID を使用してください。ルールで JSON ボディの文字列値をあらかじめエンコードします。先の例のローカルレシーバーでテストする場合は、その例の固定パスとボディを使用してください。

<a id="secure-requests-with-oauth2"></a>

## OAuth2 でリクエストを保護する

EMQX 6.0.4 以降、HTTP コネクターは OAuth2 Client Credentials をサポートします。EMQX はトークンを取得・更新し、対象リクエストに `Authorization: Bearer <access_token>` を追加します。

コネクターで **OAuth2 Client Credentials** を有効にします。

| 設定 | 仕様 |
| --- | --- |
| Token Endpoint | 必須。ユーザー情報を含まない HTTP(S) トークン URL。認証情報を転送する際は HTTPS を使用します。 |
| Client ID / Client Secret | 認可サーバーによって EMQX 用に発行された認証情報。 |
| Scope | 認可サーバーに要求するオプションのスコープ。 |
| Token Request Timeout | トークンリクエストのタイムアウト。ドキュメント上のデフォルトは 5 秒です。 |
| Enable TLS | トークンエンドポイント用の TLS 設定。対象 HTTP サーバーの TLS 設定とは別に設定します。 |

EMQX はコンテンツタイプ `application/x-www-form-urlencoded` を使用してトークンエンドポイントに HTTP `POST` を送信します。エンドポイントはフォームフィールドとして `grant_type=client_credentials`、`client_id`、`client_secret`、オプションの `scope` を受け付ける必要があります。`access_token` を含む JSON と HTTP `200` を返す必要があります。`token_type` と `expires_in` が含まれる場合、前者は `Bearer`、後者は正の整数である必要があります。このフローはトークンエンドポイントで HTTP Basic ヘッダーを使用したクライアント認証には対応していません。

OAuth2 を有効にしている場合は、コネクターまたは Sink に `Authorization` ヘッダーを追加しないでください。EMQX が生成するヘッダーと競合します。トークンの取得に失敗すると、コネクターのヘルスチェックが `disconnected` と報告します。

設定ファイルによるデプロイでは、HTTP コネクター内の `url`、`headers`、`ssl` と同じ階層に以下の `oauth2` ブロックを追加します。トークン URL とクライアント認証情報を使用環境向けに発行された値に置き換えてください。ネストされた `ssl` ブロックはトークンエンドポイントに適用されます。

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

<a id="clean-up"></a>

## クリーンアップ

自分で作成したリソースのみを削除してください。このページを共有テスト環境の準備だけに使用した場合は、以下の HTTP 固有の手順をスキップします。

ダッシュボードで `docs_http_rule`、`docs_http_sink`、使用されなくなったコネクター `docs_http` の順に削除します。このチュートリアルのレシーバーを停止して削除します。

```bash
docker stop docs-di-http
docker rm docs-di-http
```

[PostgreSQL](data-bridge-pgsql.md) または [Kafka](data-bridge-kafka.md) を続ける場合は、`emqx-integration` と `emqx-integration-network` を維持します。すべての統合チュートリアルが完了したら、各チュートリアルのクリーンアップ手順に従って対象システムのコンテナを削除し、共有テスト環境を削除します。以下のコマンドはテストブローカーのデータを削除します。

```bash
docker stop emqx-integration
docker rm -v emqx-integration
docker network rm emqx-integration-network
```

先にクイックスタートを停止していた場合は、テスト環境がポート `1883` と `18083` を解放した後に再開します。

```bash
docker start emqx-quickstart
```

このチュートリアルで作成した `http_receiver.py` ファイルも、不要になったら削除できます。

<a id="next-steps"></a>

## 次のステップ

- [メッセージを PostgreSQL に保存する](data-bridge-pgsql.md)、続いて [Kafka にメッセージを送信する](data-bridge-kafka.md)および [Kafka メッセージを MQTT で受信する](data-bridge-kafka-receive.md)。チュートリアル間で共有テスト環境を再利用してください。
- [別の統合先を選択する](data-bridges.md)。
- [ルール出力をフィルタリングして変換する](rule-get-started.md)。
- [再試行、バッファリング、フォールバックアクションを理解する](delivery.md)。
- [Webhook でイベントを転送する](webhook.md)。
