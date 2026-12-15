# CoAP Gateway

The CoAP gateway in EMQX enables you to implement publish, subscribe, and receive messages as standard with the [Publish-Subscribe Broker for the CoAP](https://datatracker.ietf.org/doc/html/draft-ietf-core-coap-pubsub-09) protocol.

Below is the feature list supported in connection mode and connectionless mode.

| Feature           | Connectionless Mode | Connection Mode |
| ----------------- | ------------------- | --------------- |
| Message Publish   | √                   | √               |
| Topic Subscribe   | √                   | √               |
| Topic Unsubscribe | ×                   | √               |
| Create connection | ×                   | √               |
| Close connection  | ×                   | √               |
| Heartbeat         | ×                   | √               |
| Authentication    | ×                   | √               |

<!--a brief introduction of the architecture-->

## Enable the CoAP Gateway

In EMQX 5, CoAP gateway can be configured and enabled through the Dashboard, REST API, and configuration file `base.hocon`. This section takes the configuration via Dashboard as an example to illustrate the operating steps.

On EMQX Dashboard, click **Extensions** -> **Gateways** on the left navigation menu. On the **Gateway** page, all supported gateways are listed. Locate **CoAP** and click **Setup** in the **Actions** column. Then, you will be directed to the **Initialize CoAP** page.

::: tip

If you are running EMQX in a cluster, the settings you made through the Dashboard or REST API will affect the whole cluster. If you only want to change the settings with one node, configure it in [`base.hocon`](../../guides/configuration/configuration.md).

:::

The EMQX CoAP Gateway supports the connectionless and connection work mode. In the connectionless mode, messages are sent as a one-off transmission and it is useful for short-lived interactions such as reading sensor data or sending simple commands. In the connection mode, the client will establish a connection with the broker before the data transfer begins:


You can choose whether to enable the connection or connectionless mode by selecting **false** or **true** under **Connection Requested**, which is **false** by default.

After confirming the connection mode, you can continue with the settings. If you don't need extensive customization, you can enable the CoAP Gateway in just 3 clicks:

1. Click **Next** in the **Basic Configuration** tab to accept all the default settings.
2. Then you will be directed to the **Listeners** tab, where EMQX has pre-configured a UDP listener on port `5683`. Click **Next** again to confirm the setting.
3. Then click the **Enable** button to activate the CoAP Gateway.

Upon completing the gateway activation process, you can return to the **Gateways** page and observe that the CoAP Gateway now displays an **Enabled** status.

<img src="./assets/coap-enabled.png" alt="CoAP gateway enabled" style="zoom:50%;" />

The above configuration can also be configured with REST API:

**Example Code:**

```bash
curl -X 'PUT' 'http://127.0.0.1:18083/api/v5/gateways/coap' \
  -u <your-application-key>:<your-security-key> \
  -H 'Content-Type: application/json' \
  -d '{
  "name": "coap",
  "enable": true,
  "mountpoint": "coap/",
  "connection_required": false,
  "listeners": [
    {
      "type": "udp",
      "name": "default",
      "bind": "5683",
      "max_conn_rate": 1000,
      "max_connections": 1024000
    }
  ]
}'
```
For a detailed REST API description, see [REST API - Gateway](../../guides/api.md).

If you have some customization needs, want to add more listeners, or add authentication rules, you can continue to read the [Customize Your CoAP Gateway section](#customize-your-coap-gateway).

The CoAP gateway only supports UDP and DTLS type listeners, for a complete list of configurable parameters, refer to: [Gateway Configuration - Listeners](https://docs.emqx.com/en/enterprise/v@EE_VERSION@/hocon/).

## Address Changes and Session Resumption in Connection Mode <Badge type="tip" text="6.3.4+" />

[Create Connection](#create-connection) returns the session token. In subsequent requests, send the session token and client ID in the `token` and `clientid` query parameters, respectively.

- **UDP address changes**: When a client's source address changes, the gateway keeps sending messages to the old address. It sends to the new address only after a request from that address passes both the client ID and session token checks. The gateway accepts ACKs, Reset messages, and responses only from the current downlink address.
- **Client ID binding**: Once a connection is bound to a client ID, the gateway rejects requests for a different ID, even if they carry a valid session token for that ID. To change client IDs, close the connection and reconnect with the new ID.
- **Resuming a CoAP session over DTLS**: To resume a CoAP session over a new DTLS session, use the same client ID and session token. If the original DTLS session used a client certificate, present the same certificate on the new session. The gateway retains the original authentication result, including ACL rules and client attributes, and uses the new DTLS session’s connection details, such as the peer address. The client continues to receive notifications for existing Observe subscriptions with their original Observe tokens, without resending Observe requests.

## Work with CoAP Clients

### Client Libraries

After establishing the CoAP gateway, you can use the CoAP client tools to test the connections and ensure everything works as expected. Below are some of the recommended CoAP client tools.

- [libcoap](https://github.com/obgm/libcoap)
- [californium](https://github.com/eclipse/californium)

## Publish/Subscribe

The CoAP gateway uses the URI path and methods defined in the [Publish-Subscribe Broker for the CoAP](https://datatracker.ietf.org/doc/html/draft-ietf-core-coap-pubsub-09) standard.

Detailed parameters refer to [Message Publish](#message-publish), [Topic Subscribe](#topic-subscribe), [Topic Unsubscribe](#topic-unsubscribe).

Starting from EMQX 6.3.3, the CoAP gateway validates the decoded topic before authorization. A publish request must use a valid MQTT topic name, while a subscribe or unsubscribe request must use a valid MQTT topic filter.

## Block-Wise Transfer

The CoAP gateway supports [CoAP Block-Wise Transfer](https://datatracker.ietf.org/doc/html/rfc7959) for payloads that are too large for a single datagram. The gateway splits outgoing payloads into blocks and reassembles incoming blocks before processing the complete payload. If a peer proposes a supported block size larger than `blockwise.max_block_size`, EMQX negotiates the transfer down to the configured maximum.

You can configure Block-Wise transfer through the REST API or a configuration file.

:::: tabs type:card

::: tab REST API

```bash
curl -X 'PUT' 'http://127.0.0.1:18083/api/v5/gateways/coap' \
  -u <your-application-key>:<your-security-key> \
  -H 'Content-Type: application/json' \
  -d '{
  "name": "coap",
  "blockwise": {
    "enable": true,
    "max_block_size": 1024,
    "max_body_size": "4MB",
    "max_concurrent_exchanges": 16,
    "max_total_size": "16MB",
    "exchange_lifetime": "247s"
  }
}'
```

:::

::: tab Configuration

```hocon
gateway.coap {
  blockwise {
    enable = true
    max_block_size = 1024
    max_body_size = "4MB"
    max_concurrent_exchanges = 16
    max_total_size = "16MB"
    exchange_lifetime = "247s"
  }
}
```

:::

::::

The Block-Wise configuration options are described below. Starting from EMQX 6.3.3, `blockwise.max_concurrent_exchanges` and `blockwise.max_total_size` limit the Block-Wise state retained by each client session.

| Configuration Item | Type | Default | Description |
| --- | --- | --- | --- |
| `blockwise.enable` | Boolean | `true` | Whether to enable Block-Wise transfer. |
| `blockwise.max_block_size` | Block Size | `1024` | Maximum block size in bytes. Available values: `16`, `32`, `64`, `128`, `256`, `512`, and `1024`. |
| `blockwise.max_body_size` | Byte Size | `"4MB"` | Maximum size of a payload after reassembly. The value must be greater than `0`. EMQX rejects a payload that exceeds this limit. |
| `blockwise.max_concurrent_exchanges` | Integer | `16` | Maximum number of Block-Wise exchanges retained by one client session. The value must be greater than `0`. When the limit is reached, a new Block1 upload receives `4.29 Too Many Requests`, and outgoing Observe notifications wait in the queue. |
| `blockwise.max_total_size` | Byte Size | `"16MB"` | Maximum total payload size retained by Block-Wise exchanges in one client session. The value must be greater than `0`. When the limit is reached, a new Block1 upload receives `4.13 Request Entity Too Large`. An outgoing Observe notification is queued if its payload can fit after another exchange releases capacity. |
| `blockwise.exchange_lifetime` | Duration | `"247s"` | How long EMQX retains temporary Block-Wise exchange state. The value must be greater than `0`. When the state expires, EMQX releases the corresponding session capacity. |

The exchange count and retained-payload limits apply independently to each client session. They do not impose a shared limit across all sessions on a listener. Queued Observe notifications resume transmission when capacity becomes available, including after retained Block-Wise state expires and EMQX releases the associated capacity.

Starting from EMQX 6.3.3, `blockwise.max_body_size`, `blockwise.max_total_size`, and `blockwise.exchange_lifetime` must be greater than `0`. The REST API rejects non-positive values without changing the saved gateway configuration.

## Customize Your CoAP Gateway

In addition to the default settings, EMQX provides a variety of configuration options to better accommodate your specific business requirements. This section offers an in-depth overview of the various fields available on the **Gateways** page. See the texts below the screenshot for a comprehensive explanation of each field.

<img src="./assets/coap-basic-conf.png" alt="image-20230420152920254" style="zoom:50%;" />

- **Connection Required**: Set whether to enable connectionless or connection mode, default: `false` (connectionless), optional values: `false` (connectionless), `true` (connection).

- **Notification Message Type**: Set the type of CoAP messages to be delivered, default: `qos`; optional values:

  - **qos**: Whether the CoAP notification needs to be acknowledged depends on the QoS level of the received message.
    - QoS 0, no acknowledgment is required from the client,
    - QoS 1/2, acknowledgment is required from the client.
  - **con**: The CoAP notification should be acknowledged by the client.
  - **non**: The CoAP notification need not be acknowledged by the client.

- **Heartbeat**: Only needed if **Connection Required** is set to `true`, set the minimum heartbeat interval to keep the connection alive; default: 30s.

- **Enable Statistics**: Set whether to allow the Gateway to collect and report statistics; default: `true`, optional values: `true`, `false`.

- **Subscriber QoS**: Set the default QoS level for subscribe requests, default: `coap`, optional values:

  - **coap**: Follow the setting in **Notification Message Type** to determine the QoS level
    - Use QoS 0 if no acknowledgment is required.
    - Use QoS 1 if acknowledgment is required.
  - **qos0**, **qos1**, **qos2**

- **Publish QoS**: Set the default QoS level for publish requests, default: `coap`, optional values: `coap`, `qos0`, `qos1`, `qos2`.

- **MountPoint**: Set a string that is prefixed to all topics when publishing or subscribing, providing a way to implement message routing isolation between different protocols, for example, *CoAP*.

  **Note**: This topic prefix is managed by the gateway. CoAP clients do not need to add this prefix explicitly when publishing and subscribing.

### Add Listeners

By default, one UDP listener with the name of **default** is already configured on port `5683`, which supports up to 1,024,000 concurrent connections. You can click **Settings** for more customized settings, click **Delete** to delete the listener, or click **Add Listener** to add a new listener.

![coap-advanced-conf](./assets/coap-advanced-conf.png)

Click **Add Listener** to open **Add Listener** page, where you can continue with the following configuration fields:

**Basic settings**

- **Name**: Set a unique identifier for the listener.
- **Type**: Select the protocol type, for CoAP, this can be either `udp` or `dtls`.
- **Bind**: Set the port number on which the listener accepts incoming connections.
- **MountPoint** (optional): Set a string that is prefixed to all topics when publishing or subscribing, providing a way to implement message routing isolation between different protocols.

**Listener Settings**

- **Max Connections**: Set the maximum number of concurrent connections that the listener can handle, default: 1024000.
- **Max Connection Rate**: Set the maximum rate of new connections the listener can accept per second, default: 1000.

**UDP Settings**

- **ActiveN**: Set the `{active, N}` option for the socket, that is, the number of incoming packets the socket can actively process. For details, see [Erlang Documentation -  setopts/2](https://www.erlang.org/doc/apps/kernel/inet.html#setopts/2).
- **Buffer**: Set the size of the buffer used to store incoming and outgoing packets, unit: KB.
- **Receive Buffer**: Set the size of the receive buffer,  unit: KB.
- **Send Buffer**: Set the size of the send buffer,  unit: KB.
- **SO_REUSEADDR**: Set whether to allow local reuse of port numbers. <!--not quite sure what this means-->

**DTLS Settings** (for DTLS listeners only)

You can set whether to enable the TLS Verify by setting the toggle switch. But before that, you need to configure the related **TLS Cert**, **TLS Key**, and **CA Cert** information, either by entering the content of the file or uploading with the **Select File** button. For details, see [Enable SSL/TLS Connections](https://docs.emqx.com/en/enterprise/v5.0/network/emqx-mqtt-tls.html).

### Configure Authentication

The client ID, username, and password are provided by the client's [Create Connection](#create-connection) request. The CoAP gateway supports the following authenticator types:

- [Built-in Database Authentication](../../guides/access-control/authn/mnesia.md)
- [MySQL Authentication](../../guides/access-control/authn/mysql.md)
- [MongoDB Authentication](../../guides/access-control/authn/mongodb.md)
- [PostgreSQL Authentication](../../guides/access-control/authn/postgresql.md)
- [Redis Authentication](../../guides/access-control/authn/redis.md)
- [HTTP Server Authentication](../../guides/access-control/authn/http.md)
- [JWT Authentication](../../guides/access-control/authn/jwt.md)
- [LDAP Authentication](../../guides/access-control/authn/ldap.md)

This part takes the Dashboard as an example to illustrate how to do the authentication configuration.

On the **Gateways** page, locate **CoAP** and click **Setup** in the **Actions** column and click **Authentication** to enter the **Authentication** tab.

Click **Create Authentication**, choose **Password-Based** or **JWT** as the **Mechanism**, and select the **Backend** as needed.

For a detailed explanation of how to configure the authenticators, you may refer to the pages listed at the beginning of this section.

Besides the Dashboard, you can also use REST API to configure the authenticator. For example, to create a built-in database authentication for CoAP gateway, you can use the code below:

```bash
curl -X 'POST' \
  'http://127.0.0.1:18083/api/v5/gateway/coap/authentication' \
  -u <your-application-key>:<your-security-key> \
  -H 'accept: application/json' \
  -H 'Content-Type: application/json' \
  -d '{
  "backend": "built_in_database",
  "mechanism": "password_based",
  "password_hash_algorithm": {
    "name": "sha256",
    "salt_position": "suffix"
  },
  "user_id_type": "username"
}'
```

::: tip

Unlike the MQTT protocol, **the gateway only supports the creation of an authenticator, not a list of authenticators (or an authentication chain)**. If no authenticator is enabled, all CoAP clients are allowed to log in.

:::

## Reference: CoAP Client Guide

### Create Connection

Only available in `Connection Mode`.

This interface is used to create a client connection to the CoAP gateway.
When the authentication of the CoAP gateway is enabled, the gateway will
verify the `clientid`, `username`, and `password` provided by this request to prevent illegal users.

**Request Parameters:**

- Method: `POST`
- URI: `mqtt/connection{?QueryString*}`, the `QueryString` is:
  - `clientid`: required parameter, UTF-8 string. The gateway uses this string as a unique identifier for the connection
  - `username`: optional parameter, UTF-8 string. Used for connection authentication.
  - `password`: optional parameter, UTF-8 string. Used for connection authentication.
- Payload: empty

**Response:**

- Return Code:
  - `2.01`: Connection created successfully. The token string for this connection will be returned in the message body.
  - `4.00`: Bad request. Detailed error information will be returned in the message body.
  - `4.01`: Not authorized. The request format is validated, but authorization failed.
- Payload: When the return code is `2.01`, the message body is `Token`, otherwise it is `ErrorMessage`.
  - `Token`: The token string to be used for subsequent requests.
  - `ErrorMessage`: the error description messages.

Take `libcoap` as an example:

```bash
# Initiate a connection request with clientid 123 and username and password admin/public.
# Returned token is 3404490787
coap-client -m post -e "" "coap://127.0.0.1/mqtt/connection?clientid=123&username=admin&password=public"

3404490787
```

:::tip
After the connection is successfully created, you can use Dashboard, REST API or CLI to check the client list in the CoAP gateway.
:::


### Close Connection

Only available in `Connection Mode`.

This interface is used to close the CoAP connection.

**Request Parameters:**
- Method: `DELETE`
- URI: `mqtt/connection{?QueryString*}`, the `QueryString` is:
  - `clientid`: required parameter, UTF-8 string. The gateway uses this string as a unique identifier for the connection
  - `token`: required parameter, using the token string returned by the "Create Connection" request
- Payload: empty

**Response:**

- Return Code:
  - `2.01`: Close connection successfully.
  - `4.00`: Bad request. Detailed error information will be returned in the message body.
  - `4.01`: Not authorized. The request format is validated, but authorization failed.
- Payload: When the return code is `2.01`, the message body is `Token`, otherwise it is `ErrorMessage`.

For example:

```bash
coap-client -m delete -e "" "coap://127.0.0.1/mqtt/connection?clientid=123&token=3404490787"
```

### Heartbeat

Only available in `Connection Mode`.

This interface is used to maintain the connection between the CoAP client and the gateway. When the heartbeat expires, the gateway deletes the session and subscription, and releases all resources for that client.

**Request Parameters:**
- Method: `PUT`
- URI: `mqtt/connection{?QueryString*}`, the `QueryString` is:
  - `clientid`: required parameter, UTF-8 string. The gateway uses this string as a unique identifier for the connection
  - `token`: required parameter, using the token string returned by the "Create Connection" request
- Payload: empty

**Response:**

- Return Code:
  - `2.01`: Close connection successfully.
  - `4.00`: Bad request. Detailed error information will be returned in the message body.
  - `4.01`: Not authorized. The request format is validated, but authorization failed.
- Payload: When the return code is `2.01`, the message body is `Token`, otherwise it is `ErrorMessage`.

For example:

```bash
coap-client -m put -e "" "coap://127.0.0.1/mqtt/connection?clientid=123&token=3404490787"
```

:::tip
The heartbeat interval is determined by the `heartbeat` option of CoAP gateway, default: 30 seconds.
:::


### Message Publish

This interface is used by the CoAP client to send messages to the specified topic. Additional identity information needs to be carried if the `Connection Mode` is enabled.

**Request Parameters:**
- Method: `POST`
- URI: `ps/{+topic}{?QueryString*}`
  -  `{+topic}` is the MQTT topic name to publish to. For example, to publish to `coap/test`, use the URI `ps/coap/test`. The decoded value must be a valid MQTT topic name and must not contain the wildcard characters `+` or `#`.
  - `{?QueryString}` is request parameters:
    - `clientid`: required in `Connection Mode` and optional in `Connectionless Mode`.
    - `token`: `Connection Mode` only, required parameter.
    - `retain` (optional): Whether to publish as a retained message. It is a boolean, default: `false`.
    - `qos`: Message QoS, which identifies the QoS level of the message and affects only how the MQTT client receives the message. Enum with `0`, `1`, `2`.
    - `expiry`: Message expiry interval in seconds, default is 0 which means never expire

- Payload: Message payload

**Response:**

- Return Code:
  - `2.04`: Publish successfully
  - `4.00`: Bad request. If the topic name is invalid, the message body is `invalid topic`.
  - `4.01`: Not authorized. The request format is validated, but authorization failed.
- Payload: When the return code is `2.04`, the message body is empty, otherwise it is `ErrorMessage`.

For example, publish a message in `Connectionless Mode`:
```bash
coap-client -m post -e "Hi, this is libcoap" "coap://127.0.0.1/ps/coap/test"
```

Or carry `clientid` and `token` in `Connection Mode`:

```bash
coap-client -m post -e "Hi, this is libcoap" "coap://127.0.0.1/ps/coap/test?clientid=123&token=3404490787"
```


### Topic Subscribe

This interface is used by the CoAP client to subscribe a topic.
Additional identity information needs to be carried if the `Connection Mode` enabled.

**Request Parameters:**
- Method: `GET`
- Options: Set `Observe` to `0`.
- CoAP Token: Use a non-empty token to identify the Observe relationship.
- URI: `ps/{+topic}{?QueryString*}`
  -  `{+topic}` is the MQTT topic filter to subscribe to. For example, to subscribe to `coap/test`, use the URI `ps/coap/test`. The decoded value must be a valid MQTT topic filter. For example, `a/#/b`, `a+/b`, and `#a` are invalid topic filters.
  - `{?QueryString}` is request parameters:
    - `clientid`: required in `Connection Mode` and optional in `Connectionless Mode`.
    - `token`: `Connection Mode` only, required parameter.
    - `qos`: Subscription QoS to indicate which MessageType (`CON` or `NON`) is used by the gateway to deliver messages to CoAP client. Enumerated with:
      - `0`: Using `NON` message to delivery
      - `1` or `2`: Using `CON`  message to delivery

- Payload: empty

**Response:**

- Return Code:
  - `2.05`: Subscribe successfully
  - `4.00`: Bad request. If the topic filter is invalid, the message body is `invalid topic`.
  - `4.01`: Not authorized. The request format is validated, but authorization failed.
- Payload: When the return code is `2.05`, the message body is empty, otherwise it is `ErrorMessage`.

For example, subscribe to `coap/test` in `Connectionless Mode`:

```bash
coap-client -m get -s 60 -O 6,0x00 -o - -T "obstoken" "coap://127.0.0.1/ps/coap/test"
```

Or, carry `clientid` and `token` to subscribe in `Connection Mode`:

```bash
coap-client -m get -s 60 -O 6,0x00 -o - -T "obstoken" "coap://127.0.0.1/ps/coap/test?clientid=123&token=3404490787"
```

The CoAP Token set by `-T "obstoken"` identifies the Observe relationship. It is separate from the URI query parameter `token`, which authenticates requests in `Connection Mode`.

### Topic Unsubscribe

This interface is used by the CoAP client to unsubscribe from a topic.

To explicitly cancel an Observe relationship, send a GET request to the same resource with `Observe: 1` and the original Observe Token.

In the current implementation, the unsubscribing operation is only available in `Connection Mode`.

**Request Parameters:**

- Method: `GET`
- Options: Set `Observe` to `1`.
- CoAP Token: Use the token from the original Observe request.
- URI: `ps/{+topic}{?QueryString*}`
  -  `{+topic}` is the MQTT topic filter to unsubscribe from. For example, to unsubscribe from `coap/test`, use the URI `ps/coap/test`. The decoded value must be a valid MQTT topic filter.
  - `{?QueryString}` is request parameters:
    - `clientid`: required in `Connection Mode` and optional in `Connectionless Mode`.
    - `token`: `Connection Mode` only, required parameter.

- Payload: empty

**Response:**

- Return Code:
  - `2.07`: Unsubscribe successfully
  - `4.00`: Bad request. If the topic filter is invalid, the message body is `invalid topic`.
  - `4.01`: Not authorized. The request format is validated, but authorization failed.
- Payload: When the return code is `2.07`, the message body is empty, otherwise it is `ErrorMessage`.

For example, unsubscribe to `coap/test` in `Connection Mode`:

```bash
coap-client -m get -O 6,0x01 -T "obstoken" "coap://127.0.0.1/ps/coap/test?clientid=123&token=3404490787"
```

### Differences from the Protocol Specification

In EMQX 6.3 releases, when a confirmable (`CON`) Observe notification is rejected by the client with a Reset message or exhausts all retransmission attempts without receiving an acknowledgement, EMQX:

- Discards the failed notification.
- Cleans up the transport and Block2 state associated with that notification.
- Retains the Observe relationship and its broker subscription.

Later resource changes may therefore continue to be delivered through the retained relationship. Retaining the relationship does not guarantee that the failed notification will be delivered again. These failures do not themselves cancel the relationship; normal client session cleanup still applies.

This behavior is retained for compatibility. It differs from [RFC 7641 section 4.5](https://www.rfc-editor.org/rfc/rfc7641.html#section-4.5), which requires the server to remove the observer after receiving a Reset message or after the final retransmission times out.

### Short Parameter Names

To reduce message size, the CoAP gateway supports short parameter names.
For example, the parameter `clientid=barx` can be written as `c=bar`. Therefore, the supported short
parameter names are listed in the following table:

| Parameter Name |  Short Name |
| -------------- | ----------- |
| `clientid`     | `c`         |
| `username`     | `u`         |
| `password`     | `p`         |
| `token`        | `t`         |
| `qos`          | `q`         |
| `retain`       | `r`         |
