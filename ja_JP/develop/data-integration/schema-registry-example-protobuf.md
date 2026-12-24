---
description: "ProtobufのPersonメッセージをデコードして名前でルーティングします。次にJSONを同じProtobufメッセージタイプにエンコードし、サブスクライバーでバイナリ出力を検証します。"
---

# ProtobufメッセージをJSONに変換およびJSONからProtobufに変換する

Protobufの`Person`メッセージをデコードして名前でルーティングします。次にJSONを同じProtobufメッセージタイプにエンコードし、サブスクライバーでバイナリ出力を検証します。

## はじめに

テスト用のEMQX Enterpriseデプロイメント、スキーマレジストリおよびルールへのダッシュボードアクセス、MQTTX CLI、Python 3.12を使用します。例では`protobuf==4.25.3`、`grpcio-tools==1.62.2`、`paho-mqtt==2.1.0`（コールバックAPIバージョン2）を使用しています。

クライアントは認証なしでローカルのブローカー`127.0.0.1:1883`を使用します。接続情報、認証情報、TLSは環境に合わせて調整してください。空の作業ディレクトリで仮想環境を作成します。

```bash
python3 -m venv .venv
. .venv/bin/activate
python -m pip install protobuf==4.25.3 grpcio-tools==1.62.2 paho-mqtt==2.1.0
```

<a id="1-register-and-compile-the-message-definition"></a>

## メッセージ定義の登録とコンパイル

以下を`person.proto`として保存します。

```protobuf
syntax = "proto2";
message Person {
  required string name = 1;
  required int32 id = 2;
  optional string email = 3;
}
```

ダッシュボードで **Smart Data Hub -> スキーマレジストリ -> Internal -> 作成** を開きます。**Name**に`protobuf_person`、**Type**に**Protobuf**、**Creation Method**に**Input**を設定します。同じ定義を貼り付けてスキーマを作成します。

マルチファイルスキーマの場合は**Upload Protobuf Bundle**を選択し、`.tar.gz`をアップロードして**Root Proto File**を指定します。エントリファイルはバンドルのルートにある必要があります。この例では単一の入力ファイルを使用します。

例のディレクトリでデバイス側のPythonモジュールをコンパイルします。

```bash
python -m grpc_tools.protoc -I. --python_out=. person.proto
```

これにより`person_pb2.py`が作成されます。EMQXのコーデック関数に渡すメッセージタイプは定義の`Person`名と一致している必要があります。

<a id="2-prepare-the-client"></a>

## クライアントの準備

以下の完全なプログラムを`person_pb2.py`の隣に`protobuf_client.py`として保存します。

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

## ProtobufをJSONにデコードする

ダッシュボードで **Integration → ルール → 作成** を開きます。**Rule ID**に`decode_protobuf_person`を設定し、以下のSQLを入力します。

```sql
SELECT
  schema_decode('protobuf_person', payload, 'Person') AS person
FROM "t/protobuf"
WHERE person.name = 'Shawn'
```

**Republish**を追加し、トピックを`person/${person.name}`、ペイロードを`${person}`、QoSを`0`、retainを`false`、Direct Dispatchを有効にします。ルールを保存します。

ターミナルAでサブスクライブして確認を待ちます。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i protobuf-json-sub -t person/Shawn
```

ターミナルBで環境を有効にして次を実行します。

```bash
python protobuf_client.py publish-binary
```

サブスクライバーは以下を受信します。

```json
{"name":"Shawn","id":1,"email":"shawn@example.com"}
```

<a id="encoding-scenario"></a>

<a id="4-encode-json-into-protobuf"></a>

## JSONをProtobufにエンコードする

再び **Integration → ルール → 作成** に戻ります。**Rule ID**に`encode_protobuf_person`を設定し、以下のSQLを入力します。

```sql
SELECT
  schema_encode('protobuf_person', json_decode(payload), 'Person') AS protobuf_person
FROM "protobuf_in"
```

**Republish**を追加し、トピックを`protobuf_out`、ペイロードを`${protobuf_person}`、QoSを`0`、retainを`false`、Direct Dispatchを有効にします。ルールを保存します。

入力を送信する前にバイナリサブスクライバーを起動します。

```bash
python protobuf_client.py receive-binary
```

`Subscribed to protobuf_out; publish the JSON input now`が表示されるのを待ちます。別のターミナルで次をパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -i protobuf-json-pub -t protobuf_in -m '{"name":"Shawn","id":1,"email":"shawn@example.com"}'
```

Pythonクライアントは`protobuf_out`と同じ`name`、`id`、`email`を表示し、終了します。これにより受信側の変換が正常に行われたことを確認できます。

## トラブルシューティングとクリーンアップ

ルールが失敗する場合は、スキーマ名、`Person`メッセージタイプ、必須フィールドを確認してください。Protobufバイトは`t/protobuf`に、JSONは`protobuf_in`に送信します。結果が届かない場合は、ルールの有効化、サブスクリプションのタイミング、トピックの認可、`name = 'Shawn'`フィルターを確認してください。

MQTTXサブスクライバーを停止します。**Integration → ルール**で2つのサンプルルールを無効化して設定を保持するか、例の使用が終わったら削除してください。`protobuf_person`を削除する前に、ルールや他の設定で参照されていないことを確認してください。アプリケーションを維持する場合は`.proto`ファイルと生成されたクライアントファイルを一緒に保管してください。
