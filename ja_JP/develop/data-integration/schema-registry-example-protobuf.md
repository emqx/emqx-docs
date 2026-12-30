---
description: "ProtobufのPersonメッセージをデコードし、名前に応じてルーティングします。次にJSONを同じProtobufメッセージ型にエンコードし、サブスクライバーでバイナリ出力を検証します。"
---

# ProtobufメッセージとJSONの相互変換

Protobufの `Person` メッセージをデコードし、名前に応じてルーティングします。次にJSONを同じProtobufメッセージ型にエンコードし、サブスクライバーでバイナリ出力を検証します。

<a id="before-you-begin"></a>

## はじめる前に

テスト用EMQX Enterprise環境、Dashboardのスキーマレジストリとルールへのアクセス権限、MQTTX CLI、Python 3.12を用意します。この例では `protobuf==4.25.3`、`grpcio-tools==1.62.2`、およびコールバックAPIバージョン2を使用する `paho-mqtt==2.1.0` を利用します。

クライアントは `127.0.0.1:1883` のローカルブローカーに認証なしで接続します。環境に合わせて接続設定、認証情報、およびTLSを変更してください。作業用マシンの空のディレクトリで、仮想環境を作成します。

```bash
python3 -m venv .venv
. .venv/bin/activate
python -m pip install protobuf==4.25.3 grpcio-tools==1.62.2 paho-mqtt==2.1.0
```

<a id="1-register-and-compile-the-message-definition"></a>

<a id="register-and-compile-the-message-definition"></a>

## メッセージ定義の登録とコンパイル

次の内容を `person.proto` として保存します。

```protobuf
syntax = "proto2";
message Person {
  required string name = 1;
  required int32 id = 2;
  optional string email = 3;
}
```

Dashboardで **Smart Data Hub -> Schema Registry -> Internal -> Create** を開きます。**Name** を `protobuf_person`、**Type** を **Protobuf**、**Creation Method** を **Input** に設定します。同じ定義を貼り付けて、スキーマを作成します。

複数のファイルで構成されるスキーマでは **Upload Protobuf Bundle** を選択し、`.tar.gz` をアップロードして **Root Proto File** を指定します。エントリーファイルはバンドルのルートに配置する必要があります。この例では単一の入力ファイルを使用します。

サンプルのディレクトリで、デバイス側のPythonモジュールをコンパイルします。

```bash
python -m grpc_tools.protoc -I. --python_out=. person.proto
```

これによって `person_pb2.py` が生成されます。EMQXのコーデック関数に渡すメッセージ型は、定義で指定された名前 `Person` と一致する必要があります。

<a id="2-prepare-the-client"></a>

<a id="prepare-the-client"></a>

## クライアントの準備

次のプログラム全体を `protobuf_client.py` として、`person_pb2.py` と同じディレクトリに保存します。

```python
import json
import os
import sys
import person_pb2
import paho.mqtt.client as mqtt
import paho.mqtt.publish as publish

HOST = os.environ.get("MQTT_HOST", "127.0.0.1")
PORT = int(os.environ.get("MQTT_PORT", "1883"))
CLIENT_ID = "protobuf-example"
INPUT_TOPIC = "t/protobuf"
OUTPUT_TOPIC = "protobuf_out"
SAMPLE = {"name": "Shawn", "id": 1, "email": "shawn@example.com"}


def encode(data):
    return person_pb2.Person(**data).SerializeToString()


def decode(data):
    person = person_pb2.Person()
    person.ParseFromString(data)
    return {"name": person.name, "id": person.id, "email": person.email}

def on_connect(client, userdata, flags, reason_code, properties):
    if reason_code.is_failure:
        raise RuntimeError(f"Connection failed: {reason_code}")
    client.subscribe(OUTPUT_TOPIC, qos=0)


def on_subscribe(client, userdata, mid, reason_codes, properties):
    if any(code.is_failure for code in reason_codes):
        raise RuntimeError(f"Subscription failed: {reason_codes}")
    print(f"Subscribed to {OUTPUT_TOPIC}; publish the JSON input now", flush=True)


def on_message(client, userdata, message):
    decoded = decode(message.payload)
    print(message.topic, json.dumps(decoded, sort_keys=True), flush=True)
    client.disconnect()


if __name__ == "__main__":
    if len(sys.argv) != 2 or sys.argv[1] not in ("publish-binary", "receive-binary"):
        raise SystemExit("Use publish-binary or receive-binary")
    if sys.argv[1] == "publish-binary":
        publish.single(INPUT_TOPIC, payload=encode(SAMPLE), qos=1,
                       hostname=HOST, port=PORT, client_id=CLIENT_ID + "-pub")
    else:
        client = mqtt.Client(mqtt.CallbackAPIVersion.VERSION2,
                             client_id=CLIENT_ID + "-sub", protocol=mqtt.MQTTv311)
        client.on_connect = on_connect
        client.on_subscribe = on_subscribe
        client.on_message = on_message
        client.connect(HOST, PORT)
        client.loop_forever()

```

<a id="decoding-scenario"></a>

<a id="3-decode-protobuf-into-json"></a>

<a id="decode-protobuf-into-json"></a>

## ProtobufからJSONへのデコード

Dashboardで **Integration → Rules → Create** を開きます。**Rule ID** を `decode_protobuf_person` に設定し、次のSQLを入力します。

```sql
SELECT
  schema_decode('protobuf_person', payload, 'Person') AS person
FROM "t/protobuf"
WHERE person.name = 'Shawn'
```

**Republish** を追加し、トピックを `person/${person.name}`、ペイロードを `${person}`、QoSを `0`、retainを `false` に設定します。Direct Dispatchを有効にし、ルールを保存します。

ターミナルAでサブスクライブし、登録完了を待ちます。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i protobuf-json-sub -t person/Shawn
```

ターミナルBで仮想環境を有効化して、次のコマンドを実行します。

```bash
python protobuf_client.py publish-binary
```

サブスクライバーで次のデータが受信されることを確認します。

```json
{"name":"Shawn","id":1,"email":"shawn@example.com"}
```

<a id="encoding-scenario"></a>

<a id="4-encode-json-into-protobuf"></a>

<a id="encode-json-into-protobuf"></a>

## JSONからProtobufへのエンコード

**Integration → Rules → Create** に戻ります。**Rule ID** を `encode_protobuf_person` に設定し、次のSQLを入力します。

```sql
SELECT
  schema_encode('protobuf_person', json_decode(payload), 'Person') AS protobuf_person
FROM "protobuf_in"
```

**Republish** を追加し、トピックを `protobuf_out`、ペイロードを `${protobuf_person}`、QoSを `0`、retainを `false` に設定します。Direct Dispatchを有効にし、ルールを保存します。

入力を送信する前に、バイナリデータを受信するサブスクライバーを起動します。

```bash
python protobuf_client.py receive-binary
```

`Subscribed to protobuf_out; publish the JSON input now` が表示されるのを待ちます。別のターミナルで次のデータをパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -i protobuf-json-pub -t protobuf_in -m '{"name":"Shawn","id":1,"email":"shawn@example.com"}'
```

Pythonクライアントは `protobuf_out` と、元のデータと同じ `name`、`id`、`email` を出力して終了するはずです。デコードが成功することで、変換されたデータを受信側で正しく処理できることが確認できます。

<a id="diagnose-and-clean-up"></a>

## トラブルシューティングとクリーンアップ

ルールの実行に失敗する場合は、スキーマ名、`Person` メッセージ型、および必須フィールドを確認します。Protobufのバイトデータは `t/protobuf` に、JSONは `protobuf_in` に送信してください。結果を受信できない場合は、ルールが有効になっているかどうか、サブスクライブのタイミング、トピックの認可、および `name = 'Shawn'` のフィルターを確認します。

MQTTXサブスクライバーを停止します。**Integration → Rules** で、後で設定を再利用するために2つのサンプルルールを無効にするか、サンプルの使用が終了している場合は削除します。`protobuf_person` を削除する前に、保持したサンプルルールも含め、ルールやその他の設定から参照されていないことを確認してください。アプリケーションのメンテナンス時は `.proto` と生成されたクライアントファイルを一緒に管理します。
