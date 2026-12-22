---
description: "使用 EMQX 将 Avro 二进制消息与 JSON 双向转换，并在订阅端验证转换结果。"
---

# 在 Avro 记录和 JSON 之间转换

先解码 MQTT 消息正文中的 Avro 数据，并以 JSON 重新发布。然后反向测试，发布 JSON，并在客户端解码收到的 Avro 记录。

## 前提条件

准备启用了 Schema Registry 的 EMQX 企业版测试部署、Dashboard、MQTTX CLI 和 Python 3.12。示例使用 `avro==1.11.3` 和 `paho-mqtt==2.1.0` 的回调 API 版本 2。它连接到无需认证的本地节点 `127.0.0.1:1883`。如果使用其他部署，请调整连接参数、凭据和 TLS 设置。

在本机的一个空目录中创建 Python 环境：

```bash
python3 -m venv .venv
. .venv/bin/activate
python -m pip install avro==1.11.3 paho-mqtt==2.1.0
```

<a id="1-register-the-avro-schema"></a>

## 注册 Avro Schema

将以下内容保存为 `user.avsc`。在 Dashboard 中，进入 **Smart Data Hub** -> **Schema Registry** -> **内部 Schema** -> **创建**。将**名称**设为 `avro_user`，**类型**设为 **Avro**，粘贴同一份 Schema 并创建。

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

设备和 EMQX 必须使用兼容的 Schema。本示例两端使用同一份记录定义。

<a id="2-prepare-the-client"></a>

## 准备客户端

将以下完整程序保存为 `avro_client.py`，与 `user.avsc` 放在同一目录中。该程序可发布二进制测试记录，也可订阅 `avro_out` 并解码收到的一条记录。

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

## 将 Avro 解码为 JSON

进入**数据集成** -> **规则** -> **创建**。将**规则 ID** 设为 `decode_avro_user`，输入：

```sql
SELECT
  schema_decode('avro_user', payload) AS avro_user
FROM "t/avro"
WHERE avro_user.name = 'Shawn'
```

添加**重新发布**动作，将主题设为 `avro_user/${avro_user.name}`，消息内容设为 `${avro_user}`，QoS 设为 `0`，Retain 设为 `false`，并启用直接投递。保存规则。

在终端 A 订阅并等待确认：

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i avro-json-sub -t avro_user/Shawn
```

在终端 B 进入示例目录，激活虚拟环境并发布二进制记录：

```bash
python avro_client.py publish-binary
```

终端 A 应在 `avro_user/Shawn` 上收到如下 JSON。字段顺序可能不同：

```json
{"name":"Shawn","favorite_number":666,"favorite_color":"red"}
```

<a id="encoding-scenario"></a>
<a id="4-encode-json-into-avro"></a>

## 将 JSON 编码为 Avro

返回**数据集成** -> **规则** -> **创建**。将**规则 ID** 设为 `encode_avro_user`，输入：

```sql
SELECT schema_encode('avro_user', json_decode(payload)) AS avro_user
FROM "avro_in"
```

编码器需要解码后的映射，因此先用 `json_decode` 处理传入的 JSON。添加**重新发布**动作，将主题设为 `avro_out`，消息内容设为 `${avro_user}`，QoS 设为 `0`，Retain 设为 `false`，并启用直接投递。保存规则。

在终端 B 启动接收二进制消息的订阅者：

```bash
python avro_client.py receive-binary
```

等待显示 `Subscribed to avro_out; publish the JSON input now`。在另一个终端发布：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -i avro-json-pub -t avro_in -m '{"name":"Shawn","favorite_number":666,"favorite_color":"red"}'
```

Python 订阅者应输出 `avro_out` 及原记录的三个字段，然后退出。以接收端成功解码的记录为准。

## 转换失败时如何排查

| 现象 | 排查方法 |
| --- | --- |
| 规则 SQL 报错 | 检查 Schema 名是否完全一致，以及设备是否使用相同的 Schema。 |
| JSON 解码失败 | 向 `avro_in` 发送 JSON，向 `t/avro` 发送原始 Avro 字节。 |
| 没有收到解码后的消息 | 检查订阅者是否已就绪、规则是否启用、`name` 是否为 `Shawn`。 |
| 设备无法解码结果 | 确认重新发布的消息内容是 `${avro_user}`，且接收端加载的是相同的 `user.avsc`。 |

## 清理

停止 MQTTX 订阅者。在**数据集成** -> **规则**中停用两条示例规则以保留配置，或在不再使用时删除。删除 `avro_user` 前，请确认没有规则或其他配置仍引用它，包括保留的停用规则。如果应用还要使用该格式，请保留 Schema 和客户端文件。有关在 EMQX 外部托管 Schema 的方式，请参见[外部 Confluent Schema Registry](schema-registry.md#外部-schema-registry)。
