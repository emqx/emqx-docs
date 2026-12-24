---
description: "ペイロードのエンコードとデコードをHTTPサービスに委譲します。この例ではXORを2回適用し、元のテキストとエンコードされた形式の両方を再パブリッシュするため、往復処理を検証できます。"
---

# カスタムHTTPコーデックの使用

ペイロードのエンコードとデコードをHTTPサービスに委譲します。この例ではXORを2回適用し、元のテキストとエンコードされた形式の両方を再パブリッシュするため、往復処理を検証できます。

XOR操作はコーデック契約を示すものであり、暗号化ではありません。この統合はHTTPシンクや外部のConfluentスキーマレジストリとは異なります。

## はじめに

テスト用のEMQX Enterpriseデプロイメント、ダッシュボードアクセス、MQTTX CLI、Python 3.12およびFlask 3.1.0を使用してください。EMQXはコーデックのエンドポイントに到達可能である必要があります。

サンプルのFlaskサービスには認証がありません。分離されたテスト環境で実行してください。

<a id="1-start-the-codec-service"></a>

## コーデックサービスの起動

新しい作業ディレクトリで環境を作成します。

```bash
python3 -m venv .venv
. .venv/bin/activate
python -m pip install Flask==3.1.0
```

以下を`myapp.py`として保存します。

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
    # 生のBase64バイト：このレスポンスはJSONエンコードしないでください。
    return base64.b64encode(result), 200, {"Content-Type": "text/plain"}

```

EMQXとFlaskが同じホスト上で直接動作している場合は、端末AでFlaskをループバックインターフェースで起動します。

```bash
flask --app myapp run --host 127.0.0.1 --port 9500
```

EMQXがコンテナ内で動作している場合は、FlaskをEMQXコンテナから到達可能なプライベートインターフェースのアドレスで`--host`を指定して起動してください。Flaskが同じ分離ネットワーク上の別コンテナで動作している場合は、Flaskコンテナ内で`--host 0.0.0.0`を使用し、そのコンテナのサービスホスト名でコーデックを登録します。登録時にはEMQXコンテナから到達可能なアドレスを使用してください。

プロセスは起動したままにしてください。この開発用サーバーは例示には十分ですが、実際のデプロイでは専用のサービスと可用性管理が必要です。

<a id="2-register-the-http-codec"></a>

## HTTPコーデックの登録

ダッシュボードで **Smart Data Hub -> スキーマレジストリ -> Internal -> Create** を開きます。

| フィールド | 値 |
| --- | --- |
| Name | `myhttp` |
| Type | **External HTTP** |
| URL | EMQXとサービスが同じホストで動作している場合は `http://127.0.0.1:9500/serde`。それ以外はEMQXから到達可能なエンドポイントを指定してください。 |
| Method | **POST** |

スキーマを作成します。この例ではPOSTのままにしてください。契約はGETもサポートしており、後述します。

<a id="3-call-the-codec-from-a-rule"></a>

## ルールからコーデックを呼び出す

ダッシュボードで **Integration → Rules → Create** を開きます。**Rule ID** に `http_codec_roundtrip` を設定し、以下のSQLを入力します。

```sql
SELECT
  schema_encode('myhttp', payload) AS encoded,
  schema_decode('myhttp', encoded) AS decoded
FROM "t/external_http"
```

このルールはサービスを2回呼び出します。1回目は入力のエンコード、2回目はその結果のデコードです。**Republish** を追加し、トピックを `external_http/out`、ペイロードを `${.}`、QoSを `0`、retainを `false`、Direct Dispatchを有効にします。ルールを保存してください。

<a id="4-verify-the-round-trip"></a>

## 往復処理の検証

端末Bでサブスクライブし、確認を待ちます。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i http-codec-sub -t external_http/out
```

端末Cでパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -i http-codec-pub -t t/external_http -m hello
```

サブスクライバーは `external_http/out` で以下の結果を受信します。

```json
{"encoded":"\u0012\u001f\u0016\u0016\u0015","decoded":"hello"}
```

両フィールドを期待される出力と比較してください。`encoded` フィールドはXOR結果を示し、`decoded` は元のテキスト `hello` を復元しています。`\u0012` のようなシーケンスはXOR結果の制御文字に対するJSONエスケープです。コーデックのHTTPレスポンスはこれらのバイトをBase64で返します。ルールが失敗した場合は、記録されたエラーとHTTPサービスのリクエストログを確認してください。

## 外部HTTP API仕様

このサービスは `schema_encode` と `schema_decode` の両方に1つのエンドポイントを公開します。

| フィールド | 意味 |
| --- | --- |
| `payload` | 関数に渡される値のBase64表現。 |
| `type` | `encode` または `decode`。 |
| `schema_name` | EMQXのExternal HTTPスキーマ名。 |
| `opts` | 設定されたオプション文字列。変更せずに渡されます。 |

**POST** がデフォルトです。JSONボディを送信し、`payload` は標準Base64を使用します。**GET** はこれらのフィールドをクエリパラメータとして送信し、`payload` はパディングなしのURLセーフBase64を使用します。既存のURLクエリパラメータは保持され、コーデックフィールドが追加されます。

成功したレスポンスはHTTPステータス **200** を返し、Base64結果をレスポンスボディに直接含める必要があります。JSONのクォートやオブジェクトでラップしないでください。

## 設定リファレンス

| フィールド | 必須 | 目的 |
| --- | --- | --- |
| Name | はい | ルール関数で使用される一意のスキーマ識別子。 |
| Type | はい | **External HTTP**。 |
| URL | はい | 完全なサービスエンドポイント。 |
| Method | はい | デフォルトは **POST**。サービスがクエリパラメータを期待する場合は **GET**。 |
| Params | いいえ | `opts` として送信されるオプション文字列。 |
| Headers | いいえ | リクエストヘッダー。デフォルトで `content-type: application/json` が付与されます。必要に応じてサービス認証ヘッダーを追加してください。 |
| Enable TLS | いいえ | TLSエンドポイントの場合に有効化。詳細は[外部リソースアクセスのTLS](../../guides/network/overview.md#tls-for-external-resource-access)を参照。 |

## トラブルシューティングと後片付け

| 症状 | 確認事項 |
| --- | --- |
| 接続失敗 | EMQXノードからコーデックURLへの解決と到達性（コンテナ境界を考慮）。 |
| サービスでのデコードエラー | POST/GETのBase64ルールの一致。GETはパディングなし。 |
| EMQXがレスポンスを拒否 | HTTP 200を返し、生のBase64を返すこと。JSONラップは不可。 |
| MQTT結果がない | サブスクライバーが準備完了しているか、ルールの入力トピックが一致しているか、Republishアクションで `${.}` を使用しているか確認。 |

サブスクライバーを停止します。**Integration → Rules** で `http_codec_roundtrip` を無効化して設定を保持するか、例の使用が終わったら削除してください。`myhttp` を削除する前に、他のルールやトランスフォーメーションで参照されていないことを確認してください。サンプルコーデックサービスが不要であれば、Flaskを **Ctrl+C** で停止してください。外部コーデックが利用不可になると、それに依存するメッセージ処理が失敗する可能性があります。運用環境で使用する前に失敗時の挙動を十分に検証してください。
