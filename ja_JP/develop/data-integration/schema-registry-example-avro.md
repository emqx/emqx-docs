---
description: "Avro MQTTペイロードをデコードしてJSONとして再パブリッシュします。次に逆方向としてJSONをパブリッシュし、デバイス側のデコーダーが同じレコードをAvro形式で受信することを検証します。"
---

# AvroレコードとJSONの相互変換

Avro MQTTペイロードをデコードしてJSONとして再パブリッシュします。次に逆方向としてJSONをパブリッシュし、デバイス側のデコーダーが同じレコードをAvro形式で受信することを検証します。

## はじめに

Schema Registry、ダッシュボードアクセス、MQTTX CLI、Python 3.12を備えたテスト用EMQX Enterpriseデプロイメントを使用してください。サンプルでは`avro==1.11.3`と`paho-mqtt==2.1.0`（コールバックAPIバージョン2）を使用しています。認証なしでローカルブローカー`127.0.0.1:1883`に接続します。別のデプロイメントの場合はクライアント接続、認証情報、TLSを適宜調整してください。

空の例ディレクトリでPythonセットアップを実行します。

```bash
python3 -m venv .venv
. .venv/bin/activate
python -m pip install avro==1.11.3 paho-mqtt==2.1.0
```

<a id="1-register-the-avro-schema"></a>

## Avroスキーマの登録

以下を`user.avsc`として保存します。ダッシュボードで **Smart Data Hub -> Schema Registry -> Internal -> Create** を開きます。**Name**に`avro_user`、**Type**に**Avro**を設定し、同じスキーマを貼り付けて作成してください。

```json
{
  "type": "record",
  "name": "myrecord1",
  "fields": [
    {"name": "name", "type": "string"},
    {"name": "favorite_number", "type": ["int", "null"]},
    {"name": "favorite_color", "type": ["string", "null"]}
  ]
}
```

デバイスとEMQXは互換性のあるスキーマを使用する必要があります。この例では両者で同じレコード定義を使用しています。

<a id="2-prepare-the-client"></a>

## クライアントの準備

以下の完全なプログラムを`user.avsc`の隣に`avro_client.py`として保存してください。バイナリのテストレコードをパブリッシュするか、`avro_out`をサブスクライブして受信したレコードをデコードできます。

```python
import io
import json
import os
import sys
from pathlib import Path
import avro.io
import avro.schema
import paho.mqtt.client as mqtt
import paho.mqtt.publish as publish

HOST = os.environ.get("MQTT_HOST", "127.0.0.1")
PORT = int(os.environ.get("MQTT_PORT", "1883"))
CLIENT_ID = "avro-example"
INPUT_TOPIC = "t/avro"
OUTPUT_TOPIC = "avro_out"
SAMPLE = {"name": "Shawn", "favorite_number": 666, "favorite_color": "red"}
SCHEMA = avro.schema.parse(Path("user.avsc").read_text())


def encode(data):
    buffer = io.BytesIO()
    avro.io.DatumWriter(SCHEMA).write(data, avro.io.BinaryEncoder(buffer))
    return buffer.getvalue()


def decode(data):
    return avro.io.DatumReader(SCHEMA).read(avro.io.BinaryDecoder(io.BytesIO(data)))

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

<a id="3-decode-avro-into-json"></a>

## AvroをJSONにデコードする

ダッシュボードで **Integration → Rules → Create** を開きます。**Rule ID**に`decode_avro_user`を設定し、以下のSQLを入力します。

```sql
SELECT
  schema_decode('avro_user', payload) AS avro_user
FROM "t/avro"
WHERE avro_user.name = 'Shawn'
```

**Republish**を追加し、トピックを`avro_user/${avro_user.name}`、ペイロードを`${avro_user}`、QoSを`0`、retainを`false`、Direct Dispatchを有効にします。ルールを保存してください。

ターミナルAでサブスクライブし、確認を待ちます。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i avro-json-sub -t avro_user/Shawn
```

ターミナルBで仮想環境と例ディレクトリを使用し、バイナリレコードをパブリッシュします。

```bash
python avro_client.py publish-binary
```

ターミナルAは`avro_user/Shawn`で以下のJSONを受信します（フィールド順は異なる場合があります）。

```json
{"name":"Shawn","favorite_number":666,"favorite_color":"red"}
```

<a id="encoding-scenario"></a>

<a id="4-encode-json-into-avro"></a>

## JSONをAvroにエンコードする

再度 **Integration → Rules → Create** を開きます。**Rule ID**に`encode_avro_user`を設定し、以下のSQLを入力します。

```sql
SELECT schema_encode('avro_user', json_decode(payload)) AS avro_user
FROM "avro_in"
```

エンコーダーはデコード済みマップを受け取るため、JSON入力には`json_decode`が必要です。**Republish**を追加し、トピックを`avro_out`、ペイロードを`${avro_user}`、QoSを`0`、retainを`false`、Direct Dispatchを有効にします。ルールを保存してください。

ターミナルBでバイナリサブスクライバーを起動します。

```bash
python avro_client.py receive-binary
```

`Subscribed to avro_out; publish the JSON input now`を待ちます。別のターミナルで以下をパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -i avro-json-pub -t avro_in -m '{"name":"Shawn","favorite_number":666,"favorite_color":"red"}'
```

Pythonサブスクライバーは`avro_out`と同じ3つのレコードフィールドを表示して終了します。この受信側のデコードがバイナリ結果を検証します。Connected状態やパブリッシャーのアックは検証になりません。

## 変換に失敗した場合

| 症状 | 確認事項 |
| --- | --- |
| ルールSQLエラー | スキーマ名が正確に一致しているか、デバイスが同じスキーマを使用しているか確認してください。 |
| JSONデコーダーエラー | JSONは`avro_in`に送信し、生のAvroバイトは`t/avro`に送信してください。 |
| デコードされたメッセージがない | サブスクライバーが準備できているか、ルールが有効か、`name`が`Shawn`か確認してください。 |
| デバイスが結果をデコードできない | Republishのペイロードが`${avro_user}`であること、受信側が同じ`user.avsc`を読み込んでいることを確認してください。 |

## クリーンアップ

MQTTXサブスクライバーを停止します。**Integration → Rules**で2つのサンプルルールを無効にして設定を保持するか、例の使用が終わったら削除してください。`avro_user`を削除する前に、ルールや他の設定で参照されていないことを確認してください。スキーマとクライアントは、この形式を使用する場合はアプリケーションソースとして保持してください。EMQX外部でホストされるスキーマについては、[External Confluent Schema Registry](schema-registry.md#external-schema-registry)を参照してください。
