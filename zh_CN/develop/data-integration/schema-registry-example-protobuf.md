---
description: "将 Protobuf Person 消息解码为 JSON 并按姓名路由，再反向编码并验证二进制输出。"
---

# 在 Protobuf 消息和 JSON 之间转换

将 Protobuf `Person` 消息解码为 JSON，并按姓名路由。然后将 JSON 编码为同一种 Protobuf 消息，并在订阅端验证二进制结果。

## 前提条件

准备 EMQX 企业版测试部署、具有 Schema Registry 和规则管理权限的 Dashboard 账户、MQTTX CLI 和 Python 3.12。示例使用 `protobuf==4.25.3`、`grpcio-tools==1.62.2` 和 `paho-mqtt==2.1.0` 的回调 API 版本 2。

客户端连接到无需认证的本地服务端 `127.0.0.1:1883`。请按部署调整连接、凭据和 TLS。在本机的空目录中创建虚拟环境：

```bash
python3 -m venv .venv
. .venv/bin/activate
python -m pip install protobuf==4.25.3 grpcio-tools==1.62.2 paho-mqtt==2.1.0
```

<a id="1-register-and-compile-the-message-definition"></a>

## 注册并编译消息定义

将以下内容保存为 `person.proto`：

```protobuf
syntax = "proto2";
message Person {
  required string name = 1;
  required int32 id = 2;
  optional string email = 3;
}
```

在 Dashboard 中进入 **Smart Data Hub** -> **Schema Registry** -> **内部 Schema** -> **创建**。将**名称**设为 `protobuf_person`，**类型**设为 **Protobuf**，**创建方式**设为**输入**，粘贴同一份定义并创建 Schema。

如果 Schema 包含多个文件，请选择**上传 Protobuf 包**，上传 `.tar.gz`，并指定**根 Proto 文件**。入口文件必须位于包的根目录。本例仅输入一个文件。

在示例目录中编译客户端 Python 模块：

```bash
python -m grpc_tools.protoc -I. --python_out=. person.proto
```

此命令会生成 `person_pb2.py`。传给 EMQX 编解码函数的消息类型必须与定义中的 `Person` 名称一致。

<a id="2-prepare-the-client"></a>

## 准备客户端

将以下完整程序保存为 `protobuf_client.py`，与 `person_pb2.py` 放在同一目录中：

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

## 将 Protobuf 解码为 JSON

在 Dashboard 中进入**数据集成** -> **规则** -> **创建**。将**规则 ID** 设为 `decode_protobuf_person`，输入：

```sql
SELECT
  schema_decode('protobuf_person', payload, 'Person') AS person
FROM "t/protobuf"
WHERE person.name = 'Shawn'
```

添加**重新发布**动作，将主题设为 `person/${person.name}`，消息内容设为 `${person}`，QoS 设为 `0`，Retain 设为 `false`，并启用直接投递。保存规则。

在终端 A 订阅并等待确认：

```bash
mqttx sub -h 127.0.0.1 -p 1883 -i protobuf-json-sub -t person/Shawn
```

在终端 B 激活虚拟环境后执行：

```bash
python protobuf_client.py publish-binary
```

订阅者应收到：

```json
{"name":"Shawn","id":1,"email":"shawn@example.com"}
```

<a id="encoding-scenario"></a>
<a id="4-encode-json-into-protobuf"></a>

## 将 JSON 编码为 Protobuf

返回**数据集成** -> **规则** -> **创建**。将**规则 ID** 设为 `encode_protobuf_person`，输入：

```sql
SELECT
  schema_encode('protobuf_person', json_decode(payload), 'Person') AS protobuf_person
FROM "protobuf_in"
```

添加**重新发布**动作，将主题设为 `protobuf_out`，消息内容设为 `${protobuf_person}`，QoS 设为 `0`，Retain 设为 `false`，并启用直接投递。保存规则。

发送输入前，先启动二进制消息订阅者：

```bash
python protobuf_client.py receive-binary
```

等待显示 `Subscribed to protobuf_out; publish the JSON input now` 后，在另一个终端发布：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -i protobuf-json-pub -t protobuf_in -m '{"name":"Shawn","id":1,"email":"shawn@example.com"}'
```

Python 客户端应输出 `protobuf_out` 及相同的 `name`、`id` 和 `email`，然后退出。客户端能解码为原字段，即表示收到了预期的二进制数据。

## 排查和清理

如果规则报错，请检查 Schema 名、`Person` 消息类型和必填字段。向 `t/protobuf` 发送 Protobuf 字节，向 `protobuf_in` 发送 JSON。如果没有收到结果，请检查规则是否启用、订阅是否已建立、主题访问权限，以及 `name = 'Shawn'` 的过滤条件。

停止 MQTTX 订阅者。在**数据集成** -> **规则**中停用两条示例规则以保留配置，或在不再使用时删除。删除 `protobuf_person` 前，确认没有规则或其他配置仍引用它，包括保留的停用规则。应用仍使用此消息类型时，请将 `.proto` 文件与生成的客户端文件一同维护。
