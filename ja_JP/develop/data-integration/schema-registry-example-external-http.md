---
description: "ペイロードのエンコードとデコードを HTTP サービスに委譲します。この例では XOR を 2 回適用し、エンコードした値と元のテキストを再パブリッシュして、往復処理を確認します。"
---

# カスタム HTTP コーデックを使用する

ペイロードのエンコードとデコードを HTTP サービスに委譲します。この例では XOR を 2 回適用し、エンコードした値と元のテキストを再パブリッシュして、往復処理を確認します。

XOR 演算はコーデックの仕様を示すためのもので、暗号化ではありません。この連携は HTTP Sink や外部 Confluent Schema Registry とは異なります。

<a id="before-you-begin"></a>

## 前提条件

テスト用の EMQX Enterprise、ダッシュボードへのアクセス権、MQTTX CLI、Flask 3.1.0 をインストールした Python 3.12 を用意します。EMQX からコーデックのエンドポイントにアクセスできる必要があります。

サンプルの Flask サービスには認証がありません。隔離されたテスト環境で実行してください。

<a id="1-start-the-codec-service"></a>

<a id="start-the-codec-service"></a>

## コーデックサービスを起動する

作業用マシンに新しいディレクトリを作成し、環境を準備します。

```bash
python3 -m venv .venv
. .venv/bin/activate
python -m pip install Flask==3.1.0
```

以下を `myapp.py` として保存します。

```python
import base64
from flask import Flask, request

app = Flask(__name__)


@app.route("/serde", methods=["POST", "GET"])
def serde():
    body = request.args if request.method == "GET" else request.get_json(force=True)
    payload64 = body["payload"]
    if request.method == "GET":
        payload64 += "=" * (-len(payload64) % 4)
        payload = base64.urlsafe_b64decode(payload64)
    else:
        payload = base64.b64decode(payload64)
    result = bytes(value ^ 122 for value in payload)
    # Raw Base64 bytes: do not JSON-encode this response.
    return base64.b64encode(result), 200, {"Content-Type": "text/plain"}

```

EMQX と Flask が同じホスト上で直接実行されている場合は、ターミナル A で Flask をループバックインターフェース上に起動します。

```bash
flask --app myapp run --host 127.0.0.1 --port 9500
```

EMQX がコンテナ内で実行されている場合は、EMQX コンテナからアクセス可能なプライベートインターフェースのアドレスを `--host` に設定して Flask を起動します。Flask が同じ隔離ネットワーク上の別のコンテナで実行されている場合は、Flask コンテナ内で `--host 0.0.0.0` を使用し、そのコンテナのサービスホスト名を使用してコーデックを登録します。コーデックを登録するときは EMQX コンテナからアクセス可能なアドレスを使用してください。

プロセスを実行したままにします。この例では開発用サーバーで十分ですが、実際のデプロイメントではコーデックサービスとその可用性を管理する必要があります。

<a id="2-register-the-http-codec"></a>

<a id="register-the-http-codec"></a>

## HTTP コーデックを登録する

**Smart Data Hub -> Schema Registry -> Internal -> Create** を開きます。

| フィールド | 値 |
| --- | --- |
| Name | `myhttp` |
| Type | **External HTTP** |
| URL | EMQX とサービスが同じホスト上で直接動作する場合は `http://127.0.0.1:9500/serde` を使用し、それ以外の場合は EMQX からアクセス可能なエンドポイントを使用します。 |
| Method | **POST** |

スキーマを作成します。この例では POST のままにします。後述するように、仕様では GET もサポートされています。

<a id="3-call-the-codec-from-a-rule"></a>

<a id="call-the-codec-from-a-rule"></a>

## ルールからコーデックを呼び出す

ダッシュボードで **Integration → Rules → Create** を開きます。**Rule ID** を `http_codec_roundtrip` に設定し、以下の SQL を入力します。

```sql
SELECT
  schema_encode('myhttp', payload) AS encoded,
  schema_decode('myhttp', encoded) AS decoded
FROM "t/external_http"
```

ルールはサービスを 2 回呼び出します。まず入力をエンコードし、その結果をデコードします。**Republish** を追加し、トピックを `external_http/out`、ペイロードを `${.}`、QoS を `0`、retain を `false` に設定し、Direct Dispatch を有効にします。ルールを保存します。

<a id="4-verify-the-round-trip"></a>

<a id="verify-the-round-trip"></a>

## 往復処理を確認する

ターミナル B でサブスクライブし、確認を待ちます。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i http-codec-sub -t external_http/out
```

ターミナル C でパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -i http-codec-pub -t t/external_http -m hello
```

サブスクライバーは `external_http/out` で次の結果を受信するはずです。

```json
{"encoded":"\u0012\u001f\u0016\u0016\u0015","decoded":"hello"}
```

両方のフィールドを期待される出力と比較します。`encoded` フィールドには XOR の結果が表示され、`decoded` は元のテキスト `hello` に戻るはずです。`\u0012` などのシーケンスは XOR の結果に含まれる制御文字の JSON エスケープです。コーデックの HTTP レスポンスでは、それらのバイトを Base64 で表します。ルールが失敗した場合は記録されたエラーと HTTP サービスのリクエストログを確認します。

<a id="external-http-api-specification"></a>

## 外部 HTTP API 仕様

サービスは `schema_encode` と `schema_decode` の両方に単一のエンドポイントを提供します。

| フィールド | 意味 |
| --- | --- |
| `payload` | 関数に渡された値の Base64 表現。 |
| `type` | `encode` または `decode`。 |
| `schema_name` | EMQX 内の外部 HTTP スキーマの名前。 |
| `opts` | 設定されたオプション文字列。そのまま渡されます。 |

デフォルトは **POST** です。JSON ボディを送信し、`payload` に標準 Base64 を使用します。**GET** はこれらのフィールドをクエリパラメーターとして送信し、`payload` には**パディングなし**の URL セーフ Base64 を使用します。既存の URL クエリパラメーターは保持され、コーデックのフィールドが追加されます。

成功時は HTTP ステータス **200** を返し、レスポンスボディに Base64 の結果を直接含める必要があります。JSON の引用符を追加したり、文字列を JSON オブジェクトでラップしたりしないでください。

<a id="configuration-reference"></a>

## 設定リファレンス

| フィールド | 必須 | 用途 |
| --- | --- | --- |
| Name | はい | ルール関数で使用する一意のスキーマ識別子。 |
| Type | はい | **External HTTP**。 |
| URL | はい | 完全なサービスエンドポイント。 |
| Method | はい | デフォルトは **POST**。サービスがクエリパラメーターを必要とする場合は **GET**。 |
| Params | いいえ | `opts` として送信するオプション文字列。 |
| Headers | いいえ | リクエストヘッダー。デフォルトでは `content-type: application/json` が指定されます。必要に応じてサービスの認証ヘッダーを追加します。 |
| Enable TLS | いいえ | TLS エンドポイントの場合は有効にします。[外部リソースへのアクセス用 TLS](../../guides/network/overview.md#tls-for-external-resource-access)を参照してください。 |

<a id="diagnose-and-clean-up"></a>

## トラブルシューティングとクリーンアップ

| 症状 | 確認事項 |
| --- | --- |
| 接続失敗 | コンテナ間のネットワーク境界を考慮し、EMQX ノードからコーデック URL の名前解決とアクセスができることを確認します。 |
| サービスでデコードエラーが発生する | POST/GET の Base64 の仕様に従います。GET ではパディングを省略します。 |
| EMQX がレスポンスを拒否する | HTTP 200 と Base64 の文字列を直接返してください。JSON でラップしないでください。 |
| MQTT の結果を受信できない | サブスクライバーの準備ができていたこと、ルールの入力トピックが一致すること、Republish アクションに `${.}` が設定されていることを確認します。 |

サブスクライバーを停止します。**Integration → Rules** で、設定を保持する場合は `http_codec_roundtrip` を無効にし、例の実行が完了したら削除してもかまいません。`myhttp` を削除する前に、保持したサンプルルールを含め、参照しているルールや変換がないことを確認してください。他の有効な設定がサンプルコーデックサービスを必要としていない場合は、**Ctrl+C** で Flask を停止します。外部コーデックが利用できない場合、それに依存するメッセージ処理が失敗する可能性があります。本番環境で使用する前に、失敗時の動作を確認してください。
