---
description: "Avro 形式の MQTT ペイロードをデコードして JSON として再パブリッシュします。続いて逆方向に JSON をパブリッシュし、デバイス側のデコーダーが同じレコードを Avro 形式で受信することを検証します。"
---

# Avro レコードと JSON を相互変換する

Avro 形式の MQTT ペイロードをデコードして JSON として再パブリッシュします。続いて逆方向に JSON をパブリッシュし、デバイス側のデコーダーが同じレコードを Avro 形式で受信することを検証します。

<a id="before-you-begin"></a>

## 前提条件

スキーマレジストリを備えたテスト用 EMQX Enterprise、ダッシュボードへのアクセス、MQTTX CLI、および Python 3.12 を使用します。サンプルはコールバック API バージョン 2 とともに `avro==1.11.3` および `paho-mqtt==2.1.0` を使用します。認証なしでローカルブローカーの `127.0.0.1:1883` に接続します。別の環境を使用する場合はクライアントの接続設定、認証情報、TLS を変更してください。

ワークステーションの空のサンプルディレクトリで、Python のセットアップを実行します。

```bash
python3 -m venv .venv
. .venv/bin/activate
python -m pip install avro==1.11.3 paho-mqtt==2.1.0
```

<a id="1-register-the-avro-schema"></a>

<a id="register-the-avro-schema"></a>

## Avro スキーマを登録する

この内容を `user.avsc` として保存します。ダッシュボードで **Smart Data Hub -> Schema Registry -> Internal -> Create** を開きます。**Name** に `avro_user`、**Type** に **Avro** を設定し、同じスキーマをペーストして作成します。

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

デバイスと EMQX は互換性のあるスキーマを使用する必要があります。この例では両方で同じレコード定義を使用します。

<a id="2-prepare-the-client"></a>

<a id="prepare-the-client"></a>

## クライアントを準備する

以下の完全なプログラムを `user.avsc` と同じディレクトリに `avro_client.py` として保存します。このプログラムはバイナリ形式のテストレコードをパブリッシュするか、`avro_out` をサブスクライブして受信レコードを1件デコードできます。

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

<a id="decode-avro-into-json"></a>

## Avro を JSON にデコードする

ダッシュボードで **Integration → Rules → Create** を開きます。**Rule ID** を `decode_avro_user` に設定し、次の SQL を入力します。

```sql
SELECT
  schema_decode('avro_user', payload) AS avro_user
FROM "t/avro"
WHERE avro_user.name = 'Shawn'
```

**Republish** を追加し、トピックを `avro_user/${avro_user.name}`、ペイロードを `${avro_user}`、QoS を `0`、Retain を `false` に設定し、Direct Dispatch を有効にします。ルールを保存します。

ターミナル A でサブスクライブし、確認を待ちます。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i avro-json-sub -t avro_user/Shawn
```

ターミナル B で仮想環境とサンプルディレクトリを使用して、バイナリレコードをパブリッシュします。

```bash
python avro_client.py publish-binary
```

ターミナル A では `avro_user/Shawn` で次の JSON を受信します（フィールドの順序は異なる場合があります）。

```json
{"name":"Shawn","favorite_number":666,"favorite_color":"red"}
```

<a id="encoding-scenario"></a>

<a id="4-encode-json-into-avro"></a>

<a id="encode-json-into-avro"></a>

## JSON を Avro にエンコードする

**Integration → Rules → Create** に戻ります。**Rule ID** を `encode_avro_user` に設定し、次の SQL を入力します。

```sql
SELECT schema_encode('avro_user', json_decode(payload)) AS avro_user
FROM "avro_in"
```

エンコーダーはデコード済みのマップを受け取るため、JSON 入力には `json_decode` が必要です。**Republish** を追加し、トピックを `avro_out`、ペイロードを `${avro_user}`、QoS を `0`、Retain を `false` に設定し、Direct Dispatch を有効にします。ルールを保存します。

ターミナル B でバイナリサブスクライバーを起動します。

```bash
python avro_client.py receive-binary
```

`Subscribed to avro_out; publish the JSON input now` が表示されるまで待ちます。別のターミナルで、次のメッセージをパブリッシュします。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -i avro-json-pub -t avro_in -m '{"name":"Shawn","favorite_number":666,"favorite_color":"red"}'
```

Python サブスクライバーは `avro_out` に続いて同じ3つのレコードフィールドを出力し、終了します。この受信側のデコードによってバイナリ結果を検証できます。Connected ステータスやパブリッシャーへの確認応答だけでは検証できません。

<a id="if-conversion-fails"></a>

## 変換に失敗する場合

| 症状 | 確認事項 |
| --- | --- |
| ルール SQL エラー | スキーマ名を正確に一致させ、デバイスで同じスキーマが使用されていることを確認します。 |
| JSON デコーダーエラー | JSON は `avro_in` に送信し、生の Avro バイトは `t/avro` に送信します。 |
| デコード済みメッセージがない | サブスクライバーの準備ができていること、ルールが有効になっていること、`name` が `Shawn` であることを確認します。 |
| デバイスが結果をデコードできない | Republish のペイロードが `${avro_user}` であること、および受信側が同じ `user.avsc` を読み込んでいることを確認します。 |

<a id="clean-up"></a>

## クリーンアップ

MQTTX サブスクライバーを停止します。**Integration → Rules** で、後で使用するために2つのサンプルルールを無効化して設定を保持するか、例の使用が終了した場合は削除します。`avro_user` を削除する前に、保持したサンプルルールを含め、ルールや他の設定から参照されていないことを確認します。この形式を使用する予定がある場合は、スキーマとクライアントをアプリケーションのソースとして保持してください。EMQX の外部でホストされているスキーマについては、[外部 Confluent スキーマレジストリ](schema-registry.md#external-schema-registry) を参照してください。
