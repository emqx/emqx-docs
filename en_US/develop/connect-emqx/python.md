# Connect via Python SDK

[Eclipse Paho Python](https://github.com/eclipse/paho.mqtt.python) is a Python language client library under the Eclipse Paho project, which can connect to MQTT Broker to publish messages, subscribe to topics and receive Published message.

Install using the PyPi package management tool:

```bash
pip install paho-mqtt
```

## Paho Python usage example

This example contains the complete code of Paho Python in Python connecting to EMQX, sending and receiving messages:


```python
import secrets

import paho.mqtt.client as mqtt

# broker.emqx.io gives each username its own topic space.
# Use this username in every client that should exchange messages with this one.
USERNAME = f'emqx-{secrets.token_hex(8)}'
print(f'Username: {USERNAME}')

#Connection success callback
def on_connect(client, userdata, flags, rc):
    print('Connected with result code '+str(rc))
    client.subscribe('testtopic/#')

# Message receiving callback
def on_message(client, userdata, msg):
    print(msg.topic+" "+str(msg.payload))

client = mqtt.Client()
client.username_pw_set(USERNAME)

# Specify callback function
client.on_connect = on_connect
client.on_message = on_message

# Establish a connection
client.connect('broker.emqx.io', 1883, 60)
# Publish a message
client.publish('emqtt',payload='Hello World',qos=0)

client.loop_forever()
```


## Paho Python MQTT 5.0 support

Currently, Paho Python is still adapting to MQTT 5.0 and has not yet been fully supported it.
