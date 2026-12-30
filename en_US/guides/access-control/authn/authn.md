# Authentication

Authentication is the process of verifying the identity of a client. It is an essential part of most applications and can help to protect our services from illegal client connections.

EMQX supports several authentication mechanisms and also supports [TLS X.509](https://en.wikipedia.org/wiki/X.509) certificate authentication and [TLS-PSK](https://www.rfc-editor.org/rfc/rfc4279) authentication, which offers an option for the authentication request between the client and the server side.

This section covers the basic concepts of identity authentication and the settings.

::: tip

By default, EMQX does not enable the authentication feature, meaning it allows all clients to connect. If you are using it in a production environment, configure at least one authentication method in advance.

:::

## Authentication Mechanism

The authentication mechanisms supported in EMQX include:

- X.509 Certificate Authentication
- JWT authentication
- Username/password authentication
- Enhanced authentication of MQTT 5.0
- PSK Authentication

### X.509 Certificate Authentication

EMQX supports [X.509 certificate authentication](./x509.md) for client authentication. Using X.509 certificate authentication in EMQX, clients and servers can establish trusted connections through TLS/SSL, ensuring the authenticity of communication parties and the integrity of the data transmitted. EMQX allows for both one-way and two-way authentication: one-way authentication, where only the server is authenticated by the client, and two-way authentication, where both client and server mutually verify each other's certificates. This flexibility caters to various levels of security requirements and deployment scenarios.

### JWT Authentication

[JSON Web Token (JWT)](https://jwt.io/) is a token-based authentication mechanism that does not rely on the server to retain client authentication or session information.

The client carries the JWT in the connection request, and EMQX uses the pre-configured secret or public key to verify the JWT signature. If the user configures a JWKS endpoint, the JWT authenticator verifies the JWT signature using the list of public keys queried from the JWKS endpoint.

### Password Authentication

EMQX supports the simplest and most popular password authentication, which requires the client to provide credentials indicating identities, such as username, client ID, and the corresponding password. In some cases, users may choose to use some fields in the TLS certificate (such as the certificate's Common Name) as the client's identity credentials. Either way, these credentials are stored in advance in a database, where passwords are usually stored in salted and hashed forms.

This is how password authentication in EMQX works: The client will carry the identity credentials when initiating a connect request, EMQX will query the database for the hashed password corresponding to the identity credentials provided by the client, and will only accept the connection after the match is successful.
![emqx-authn-flow](./assets/emqx-authn-flow.png)

Besides the built-in database, EMQX also supports integration with various backend databases for password authentication, including MySQL, PostgreSQL, MongoDB, and Redis.

EMQX can also be configured to delegate authentication work to external services, such as an HTTP server developed by our users.

### MQTT 5.0 Enhanced Authentication

[MQTT 5.0 enhanced authentication](https://www.emqx.com/en/blog/mqtt5-enhanced-authentication) extends the basic authentication to include challenge/response style authentication. The implementation of enhanced authentication allows the use of various more secure authentication mechanisms, such as Salted Challenge Response Authentication Mechanism (SCRAM) authentication, Kerberos authentication, etc. The concrete EMQX implementation of the enhanced authentication supports SCRAM user management through our built-in database and external HTTP services.

### PSK Authentication

[Pre-shared key (PSK) authentication](../../../develop/tls/psk.md) uses a secret key shared by the client and EMQX to authenticate the TLS connection. With a compatible certificate-free PSK cipher suite, clients and EMQX can establish TLS connections without certificates. This can reduce certificate management overhead in resource-constrained environments. RSA-PSK cipher suites still require an RSA server certificate and its private key.

## EMQX Authenticator

EMQX supports below authentication methods (referred to as authenticator hereafter) based on the authentication mechanism and backend database used:

| Mechanism      | Database          | Description                                                  |
| -------------- | ----------------- | ------------------------------------------------------------ |
| Password-Based | Built-in Database | [Authentication with Mnesia database as credential storage](./mnesia.md) |
| Password-Based | MySQL             | [Authentication with MySQL database as credential storage](./mysql.md) |
| Password-Based | PostgreSQL        | [Authentication with PostgreSQL database as credential storage](./postgresql.md) |
| Password-Based | MongoDB           | [Authentication with MongoDB database as credential storage](./mongodb.md) |
| Password-Based | Redis             | [Authentication with Redis database as credential storage](./redis.md) |
| Password-Based | LDAP              | [Authentication with LDAP server as credential storage](./ldap.md) |
| Password-Based | HTTP Server       | [Authentication using external HTTP API for credential verification](./http.md) |
| JWT            |                   | [Authentication using JWT](./jwt.md)                         |
| SCRAM          | Built-in Database | [Authentication using SCRAM](./scram.md)                     |
| SCRAM          | HTTP Server       | [Authentication using RESP API-Based SCRAM](./scram_restapi.md) |
| GSSAPI         | Kerberos          | [Authentication using GSSAPI with Kerberos](./kerberos.md)   |
| Rule-Based     |                   | [Authentication using Client-info](./cinfo.md)                         |

## Authentication Chain

EMQX supports the creation of an authentication chain, which allows multiple authenticators to be evaluated in a defined sequence. Each authenticator in the chain must be of a different type (e.g., one HTTP, one LDAP, one built-in database).

::: tip

Currently, EMQX only supports creating an authentication chain for MQTT clients. Gateways do not support authentication chains and should use a single authenticator instead.

:::

When the X.509 certificate-based authentication is applied, it is always executed before performing the authentication chain.

### How the Authentication Chain Works

With the authentication chain configured, EMQX first tries to retrieve the matching authentication information from the first authenticator, if fails, it switches to the next authenticator to continue the process.

Here’s how it works, using password-based authentication as an example:

1. **Evaluate Preconditions (if configured):**
   If the authenticator has a [precondition](#authenticator-preconditions), EMQX first evaluates the expression based on client attributes information (e.g., `listener`, `clientid`, `username`).
   - If the expression evaluates to `true`, the authenticator is invoked.
   - If not, the authenticator is skipped.
2. **Execute the Authenticator:**
   - If credentials are found and valid (e.g., the password is correct), the client is authenticated successfully and allowed to connect.
   - If credentials are found but invalid, the client is denied access.
   - If no credentials are found, EMQX moves to the next authenticator in the chain.

3. **Handle Disabled Authenticators and Backend Failures:**
   EMQX skips a disabled authenticator. When an authenticator backend fails, for example, because its database is unavailable, EMQX follows the configured [backend failure handling](#configure-authentication-backend-failure-handling) to continue to the next authenticator or deny the client.
4. **Fallback Behavior:**
   If all authenticators are skipped or none can authenticate the client, EMQX denies the connection by default.

![](./assets/authn-chain.png)

### Authenticator Preconditions

Starting from EMQX 5.9, you can assign a precondition to each authenticator to control whether it should be invoked for a given client. A precondition is a [Variform expression](../../configuration/configuration.md#variform-expressions) that evaluates client attributes (such as `listener`, `username`, `clientid`, etc.). If the expression does not evaluate to `true`, the authenticator is skipped.

This feature enables conditional logic in the authentication chain. It allows for fine-grained control over authentication logic, such as applying different authenticators for clients connecting through different listeners or based on client attributes. EMQX can then invoke authenticators only when appropriate and avoid unnecessary requests to external systems.

#### Supported Client Attributes in Precondition

Supported client attributes in a precondition include:

- `username`: The username of the client
- `password`: The password of the client
- `clientid`: The client ID of the client
- `client_attrs.*`: The client attributes of the client
- `cert_common_name`: The subject field from the client's TLS certificate
- `cert_subject`: The Common Name (CN) from the client's TLS certificate
- `peersni`: The SNI (Server Name Indication) sent by the TLS client
- `listener`: The listener ID (e.g. `tcp:default`)
- `zone`: The associated config zone

#### Precondition Examples

To authenticate clients connected via different listeners using different authenticators:

- HTTP authenticator for clients on `tcp:default`:

  ```
  str_eq(listener, 'tcp:default')
  ```

- PostgreSQL authenticator for clients on `ssl:default`:

  ```
  str_eq(listener, 'ssl:default')
  ```

To combine a JWT authenticator with a password-based authenticator in one authentication chain, configure the JWT authenticator with the following precondition:

```
is_jwt(password)
```

Starting from EMQX 6.3.0, this precondition returns `true` only when the password is structurally a JWT. EMQX invokes the JWT authenticator for JWT passwords. If the password is not a JWT or is absent, EMQX skips the JWT authenticator and continues to the next authenticator in the chain.

### Configure Authentication Backend Failure Handling <Badge type="tip" text="6.3.3+" />

The `authentication_settings.ignore_backend_failures` setting determines how EMQX handles authentication backend failures. These failures include backend errors, malformed backend responses, precondition evaluation errors, unavailable JWT verification keys, unreachable databases, and request timeouts. The setting applies under both [security profiles](../security-profile.md):

| Value | `legacy` | `hardened` |
| --- | --- | --- |
| `per_security_profile` (default) | Ignore the failure and continue to the next authenticator. | Deny the client. |
| `true` | Ignore the failure and continue to the next authenticator. | Ignore the failure and continue to the next authenticator. |
| `false` | Deny the client. | Deny the client. |

For example, if no higher-priority configuration source overrides this setting, add the following to `base.hocon` to preserve the behavior selected by the active security profile:

```hocon
authentication_settings.ignore_backend_failures = per_security_profile
```

`GET /api/v5/authentication/settings` returns `ignore_backend_failures` as the JSON string `"per_security_profile"` or the JSON Boolean value `true` or `false`. `PUT /api/v5/authentication/settings` accepts the same values. When the setting is not configured, the `GET` request returns `"per_security_profile"`. Before EMQX 6.3.3, the field was a Boolean and the default response was `false`.

::: warning Check the Stored Value After Upgrading
Before EMQX 6.3.3, `GET /api/v5/authentication/settings` returned `ignore_backend_failures` as `false` by default. If an API client submitted the complete response as the body of a `PUT` request, EMQX might have persisted `false` even if the user did not explicitly set the field. After upgrading to EMQX 6.3.3, a stored value of `false` causes the `legacy` profile to deny the client when an authentication backend fails. To preserve the previous `legacy` behavior, set the value to `per_security_profile` after all nodes have been upgraded.

During a rolling upgrade, follow the [rolling upgrade precautions](../security-profile.md#rolling-upgrade).
:::

## External Resource Cache

EMQX provides a node-level caching mechanism for authentication results retrieved from external backends, such as MySQL, MongoDB, or Redis. This cache is designed to improve the performance of authentication result lookups and reduce repeated access to external resources, especially in high-throughput environments.

::: tip Note

The external resource cache applies only to external data sources. For local sources such as the built-in database authenticators, EMQX does not use this cache.

:::

### How External Resource Cache Works

The external resource cache stores authentication results at the node level. These results are shared across all client sessions on the same node and help avoid redundant queries to external authentication backends.

1. A client connects and triggers authentication.
2. EMQX checks the cache for a previously stored result:
   - If a valid result is found, it counts as a **Cache Hit**, and no call to the external backend is made.
   - If no result is found, it counts as a **Cache Miss**, and EMQX queries the external backend.

3. The result returned from the backend is stored in the cache for future use, incrementing the **Cache Insert** metric.

This mechanism helps reduce latency, minimize backend usage, and maintain system responsiveness under load.

### Enable and Configure External Resource Cache

You can enable and configure the external resource cache through the EMQX Dashboard:

1. Navigate to **Access Control** -> **Authentication**.

2. Click the **External Resource Cache Settings** button in the upper-right corner. A side panel will appear from the right.

3. In the panel, use the **Enable External Resource Cache** button to turn the caching feature on or off. Once enabled, configure the following cache settings:

   | Field Name                        | Description                                                  |
   | --------------------------------- | ------------------------------------------------------------ |
   | **Maximum Number of Cache Items** | Maximum number of cached entries per node. Default: `1,000,000`. |
   | **Maximum Memory**                | Limit on cache memory usage. Default: `100 MB`.              |
   | **Cache TTL**                     | Duration a cached entry remains valid. Default: `1 minute`.  |

4. Click **Update** to apply the settings.

These settings are applied cluster-wide to ensure consistent behavior across all nodes.

### Monitor External Resource Cache Status

<!--@include: ../monitor-cache-status.md-->

## Super User

Usually, authentication only verifies the client's identity credentials, and whether the client has the right to publish and subscribe to certain topics is determined by the authorization system. But EMQX also provides a super user role and a permission preset feature to facilitate the follow-up publish/subscribe authorization steps.

::: tip

Permission preset is supported in JWT and HTTP authentication. An [Access Control List (ACL)](./acl.md) of publish/subscribe permissions owned by the current client will be carried via the JWT Payload and HTTP response body. Permissions will be preset to the client after passing the authentication.

:::

You can check if a user is a superuser with the  `is_superuser` field in a database query, HTTP response, or JWT claims.

## Override Client IDs from Authentication Results

For an MQTT client, an authentication backend can return `clientid_override` in a successful authentication result. The value must be a non-empty string containing the complete replacement Client ID. EMQX applies it after authentication and before opening the client session. If the field is absent or empty, EMQX keeps the previously determined Client ID.

Use this mechanism when the replacement Client ID depends on trusted information available only after authentication, such as a tenant identifier returned by the authentication backend. In multi-tenant deployments, this allows EMQX to include the tenant identity in the effective Client ID and avoid session conflicts when clients in different tenants use the same original Client ID. If EMQX can construct the replacement Client ID from connection information before authentication, use `mqtt.clientid_override` instead. For details about choosing a mechanism, execution order, and failure behavior in multi-tenant deployments, see [Client ID Isolation](../../multi-tenancy/namespace-global-settings.md#client-id-isolation).

Use only one Client ID override mechanism for an MQTT connection. If both mechanisms are configured, the authentication-result override runs later and replaces the Client ID produced by `mqtt.clientid_override`.

::: warning

Starting from EMQX 6.3.1, gateway protocols do not support Client ID overrides from authentication results. For a client connected through a gateway, EMQX ignores `clientid_override`, keeps the Client ID determined by the gateway protocol, and logs a warning with `gateway_authn_clientid_override_not_supported`.

:::

### Configure an Authentication Backend

`clientid_override` is an authentication-result field, not a common Dashboard setting shared by all authenticators. Configure each supported authentication backend as follows:

| Authentication Backend | How to Provide `clientid_override` |
| --- | --- |
| [HTTP](./http.md) | Return `clientid_override` as a top-level string field in the successful JSON response. |
| [JWT](./jwt.md) | Add `clientid_override` as a top-level string claim in the JWT payload. |
| [LDAP](./ldap.md) | Store the value in an LDAP attribute. Set **Client ID Override Attribute** to the name of that attribute. The default attribute name is `clientIdOverride`. |
| [MongoDB](./mongodb.md) | Store the value in a document field. Set **Client ID Override Field** to the name of that field. The default field name is `clientid_override`. |
| [MySQL](./mysql.md) | Return the value in a query result column named `clientid_override`. |
| [PostgreSQL](./postgresql.md) | Return the value in a query result column named `clientid_override`. |
| [Redis](./redis.md) | Store the value in a `clientid_override` field and include that field in the query command. |

If you use the replacement Client ID for Client ID isolation, ensure that it is globally unique.

## Bind Client Identity to Credentials

Authentication proves that a client holds a valid credential, such as a password, a token, or a certificate. It does not prove that every identity field of the connection is bound to that credential. An authenticator verifies only the fields that it checks. Client-supplied identity values that it does not check remain unverified by that authenticator.

After authentication, EMQX uses identity fields for the following purposes:

- **Sessions**: EMQX identifies a session by its Client ID only. When a client connects with the Client ID of an existing session, EMQX disconnects the existing connection. If the new connection sets `Clean Start = 0`, it resumes the existing session, including the subscriptions that EMQX authorized for the previous owner.
- **Authorization**: Authorization rules and the `${clientid}`, `${username}`, and `${client_attrs.NAME}` placeholders use the values of these fields.
- **Tenant isolation**: In [multi-tenancy](../../multi-tenancy/namespace-overview.md), the `client_attrs.tns` attribute determines the namespace of the client.

Make sure that each identity field that your deployment relies on for these purposes either comes from a trusted source or is verified by an authenticator.

### Sources of Identity Fields

The following table lists where each identity field comes from and when you can trust it.

| Identity Field | Source | Trusted When |
| --- | --- | --- |
| Client ID | The `CONNECT` packet, unless EMQX sets a different value, for example with `mqtt.use_username_as_clientid` or `peer_cert_as_clientid`. If the packet contains an empty Client ID and no other ID has been set, EMQX generates one. | An authenticator verifies that the Client ID is bound to the credential, or EMQX replaces it with a verified value |
| Username | The `CONNECT` packet, unless EMQX replaces it with `peer_cert_as_username` | A password-based authenticator uses the username to look up the credential and successfully verifies the password. The username is also trusted if an authenticator verifies it against the credential, for example with a JWT claim check, or if EMQX maps it from a trusted certificate field. See the Certificate fields row for the conditions that apply to certificate fields. |
| Certificate fields (used by `peer_cert_as_username`, `peer_cert_as_clientid`, and certificate placeholders) | A client certificate presented directly to EMQX, or supported certificate fields (such as the Common Name) forwarded by a TLS-terminating proxy over Proxy Protocol v2 | For direct TLS, EMQX requires a client certificate and verifies it against a CA that you control. When a proxy terminates TLS, the trusted proxy must require and verify the client certificate before forwarding its fields. Only that proxy can reach the EMQX listener. See [Certificate Information Mapping](./x509.md#certificate-information-mapping). |
| Client address (`${peerhost}`, deprecated for [authentication templates](#authentication-placeholders)) | The TCP peer address, or the address reported by Proxy Protocol or by forwarded headers on WebSocket listeners | Only a trusted proxy can reach a listener that uses Proxy Protocol or forwarded headers. For WebSocket headers, the proxy also replaces any client-supplied address header with one based on the address it observed. |
| Client attributes extracted by `mqtt.client_attrs_init` | Extracted before authentication from fields such as the username, the Client ID, or the client certificate | The source field is trusted |
| Client attributes returned by an authenticator | The `client_attrs` object in a verified JWT or a successful HTTP authentication response | The trusted JWT issuer or HTTP authentication service sets or validates the attribute based on the verified identity. Protect the connection to the HTTP authentication service. |

### Bind Client IDs and Usernames

Use one of the following methods to make sure that a client can connect only with a Client ID bound to its credential:

- **Use the username as the Client ID**: Set `mqtt.use_username_as_clientid = true`. EMQX replaces the Client ID with the username, and the password-based authenticator verifies the username.
- **Built-in Database**: Set **UserID Type** (`user_id_type`) to `clientid`. EMQX then looks up the credential by the Client ID. See [Built-in Database](./mnesia.md).
- **Database authenticators**: Include `${clientid}` in the query so that the query returns a credential only for a matching pair of username and Client ID. For example, with MySQL:

  ```sql
  SELECT password_hash, salt FROM mqtt_user WHERE username = ${username} AND clientid = ${clientid} LIMIT 1
  ```

- **HTTP Server**: Send `${clientid}` together with the credential to the authentication service. The service returns `deny` if the Client ID is not bound to the credential. See [HTTP Server Authentication](./http.md).
- **JWT**: Add a JWT claim check with `${clientid}` as the expected value. For example, check the `clientid` claim. In the Dashboard, add the check under **Payload**. In the configuration file, add it to `verify_claims`. See [JWT Authentication](./jwt.md).
- **X.509 certificate**: Set `peer_cert_as_clientid` to map a certificate field to the Client ID, on a listener that enforces mutual TLS. See [Certificate Information Mapping](./x509.md#certificate-information-mapping).
- **Client-Info**: Add a check that denies the connection when the Client ID differs from a verified value. For example, on a listener that enforces mutual TLS, the condition `str_neq(clientid, cert_common_name)` with the result `deny` rejects a client whose Client ID differs from the common name of its certificate. Place the Client-Info authenticator before the authenticator that verifies the credential. See [Client-Info Authentication](./cinfo.md).

When an authenticator does not check the username, bind the username in the same way. For example, add a JWT claim check with the expected value `${username}`, or map the username from a verified certificate with `peer_cert_as_username`.

### Bind Gateway Client Identities

The same rule applies to clients that connect through a gateway. The table below shows where each gateway gets the Client ID. If your authentication configuration supports the `${clientid}` placeholder, you can use it to reference the gateway client's ID.

| Gateway | Client ID Source | Credential Available to the Authenticator |
| --- | --- | --- |
| [MQTT-SN](../../../develop/gateway/mqttsn.md) | The Client ID field of the `CONNECT` message | None. The `CONNECT` message carries no username or password. |
| [CoAP](../../../develop/gateway/coap.md) (connection mode) | The `clientid` parameter of the request that creates the connection | The `username` and `password` parameters of the same request |
| [LwM2M](../../../develop/gateway/lwm2m.md) | The Endpoint Name, or the non-standard `device_id` registration parameter | None in the standard registration request |
| [STOMP](../../../develop/gateway/stomp.md) | Generated by EMQX | The `login` and `passcode` headers |
| [OCPP](../../../develop/gateway/ocpp.md) | The charge point identity in the connection URL path | The username and password of HTTP Basic authentication |
| [GB/T 32960](../../../develop/gateway/gbt32960.md) | The Vehicle Identification Number (VIN) of the login command | None. The VIN is also used as the username. |
| [JT/T 808](../../../develop/gateway/jt808.md) | The terminal phone number | The authentication code issued by the registration service |
| [NATS](../../../develop/gateway/nats.md) | Generated by EMQX by default | The `user` and `pass` fields of the `CONNECT` message |

Apply the following guidance:

- When the client sets the Client ID and also sends a credential, as with CoAP and OCPP, configure the authenticator to verify that the Client ID is bound to the credential. See [Bind Client IDs and Usernames](#bind-client-ids-and-usernames).
- When protocol messages carry no secret credentials such as a password, as with MQTT-SN, standard LwM2M registration, and GB/T 32960, the authenticator can check the values the client claims but cannot use those values alone to verify the client's identity. Allow only trusted networks to reach these listeners, with the listener `access_rules` setting and network firewall rules.
- For JT/T 808, make the registration service issue each authentication code for one phone number, and verify the pair of phone number and authentication code during authentication.

### Use Trusted Client Attributes

If authorization rules or multi-tenancy use [client attributes](../../../develop/client-attributes/client-attributes.md), check where each attribute comes from. EMQX extracts the attributes configured in `mqtt.client_attrs_init` from client-supplied fields before authentication. Rely on an extracted attribute only if its source field is verified. Examples include a certificate field on a listener that enforces mutual TLS and a username that a password-based authenticator verifies.

If the source field is not verified, have a trusted JWT issuer or HTTP authentication service set or validate the attribute based on the verified identity. An attribute returned by an authenticator overwrites an extracted attribute with the same name after authentication.

## Password Hashing

Storing a password in plain text would mean that anyone who looked through the database would be able to just read the user’s passwords. Therefore it is recommended to use password hashing algorithms to store the password as the generated hash. EMQX supports a variety of password hashing algorithms to meet various security requirements.

Besides, EMQX also supports adding salt to hashing, the unique hash produced by adding the salt (password_hash) can protect us against different attacks.

### Workflow

The workflow of password hashing is as follows:

1. EMQX authenticator uses the configured query statement to query qualified identity credentials from the database, including hashed passwords and salt values;
2. When a client tries to connect, EMQX authenticator hashes the password provided by the client with the configured hash algorithm and the queried salt value;
3. EMQX authenticator compares the hash password queried from the database in step 1 with the hash value calculated in step 2. If they match, it allows the permission request.

Below is the hashing algorithms EMQX supports:

```
# simple algorithms
password_hash_algorithm {
  name = sha256             # plain, md5, sha, sha512
  salt_position = suffix    # prefix, disable
}

# bcrypt
password_hash_algorithm {
  name = bcrypt
}

# pbkdf2
password_hash_algorithm {
  name = pbkdf2
  mac_fun = sha256          # md4, md5, ripemd160, sha, sha224, sha384, sha512
  iterations = 4096
  dk_length = 32           # optional, Unit: Byte
}
```

Note that there can be large performance differences between different hashing algorithms, so use your discretion. For reference, here are the average runtimes achieved after running each hashing algorithm 100 times on a 4-core 8GB machine:

![](./assets/hash-compare.png)

## Authentication Placeholders

EMQX supports using placeholders in the query statements and HTTP requests. During the authentication step, these placeholders will be replaced with actual client information to construct a query or HTTP request that matches the current client.

A valid placeholder follows the format `${PATH.TO.VALUE}`, where PATH.TO.VALUE is a dot-notated path to a value in an object. Valid characters include letters, digits, dots (`.`), and underscores (`_`). Placeholders containing unsupported characters will be treated as plain text.

For example, in EMQX MySQL authenticator, The default query SQL uses the placeholder `${username}`:

```
SELECT password_hash, salt FROM mqtt_user where username = ${username} LIMIT 1
```

So, when a client (name: `emqx_u`) initiates a connect request, the constructed query statement is like:

```
SELECT password_hash, salt FROM mqtt_user where username = 'emqx_u' LIMIT 1
```

EMQX currently supports the following placeholders:

- `${clientid}`:  It will be replaced by the client ID at runtime. The client ID is normally explicitly specified by the client in the `CONNECT` packet. If `use_username_as_clientid` or `peer_cert_as_clientid` is enabled, this field will be overridden by the username, fields in the certificate, or the content of the certificate.

- `${username}`: It will be replaced with the username at runtime. The username comes from the `Username` field in the `CONNECT` packet. If `peer_cert_as_username` is enabled, it will be overridden by the fields or the content of the certificate.

- `${password}`: It will be replaced with the password at runtime. The password comes from the `Password` field in the `CONNECT` packet.

- `${peerhost}`: It is replaced with the client's source IP address at runtime. When [Proxy Protocol](http://www.haproxy.org/download/1.8/doc/proxy-protocol.txt) is enabled, this placeholder uses the source IP address reported by the proxy.

- `${peerport}`: Starting from EMQX 6.3.0, it is replaced with the client's source port at runtime, for example, `51544`. When Proxy Protocol is enabled, this placeholder uses the source port reported by the proxy.

- `${peername}`: Starting from EMQX 6.3.0, it is replaced with the client's source IP address and port at runtime. For an IPv4 address, the value uses the `IP:port` format, for example, `192.168.0.1:51544`. For an IPv6 address, the address is not enclosed in square brackets, for example, `2001:db8::1:51544`. When Proxy Protocol is enabled, this placeholder uses the source IP address and port reported by the proxy.

- `${cert_subject}`: It will be replaced by the subject of the client's TLS certificate at runtime. If the load balancer sends client certificate information to the TCP listener, ensure that Proxy Protocol v2 is in use.

- `${cert_common_name}`: It will be replaced by the Common Name of the client's TLS certificate at runtime. If the load balancer sends client certificate information to the TCP listener, ensure that Proxy Protocol v2 is in use.

- `${client_attrs.NAME}`: A client attribute. `NAME` will be replaced by an attribute name set based on predefined configurations at runtime. For details about the client attributes, see [MQTT Client Attributes](../../../develop/client-attributes/client-attributes.md).

- `${zone}`: It will be replaced with the client's Zone at runtime. The `${zone}` placeholder can be used directly in authentication templates. For details about the Zone configuration, see [Zone Override](../../configuration/configuration.md#zone-override).

  For example, the following ACL rule uses `${zone}` to dynamically apply permissions based on a client’s assigned Zone:

  ```
  {allow, all, all, ["${zone}/${username}/#"]}
  ```

::: tip
The `${peerhost}` and `${peerport}` placeholders are deprecated. They remain supported for backward compatibility. For new templates, use `${peername}` where supported.
:::

## Configure Authentication

EMQX provides three ways to configure the authentication: Dashboard, Configuration file and HTTP API.

### Configure Authentication via Dashboard

EMQX Dashboard is an intuitive way to configure EMQX authenticators, where you can check their status or customize the settings. For example, as shown in the screenshot below, you have configured 2 authenticators: password authentication based on built-in database and JWT authentication.

![](./assets/authn-dashboard-2.png)

### Configure Authentication via Configuration File

You can also configure EMQX authenticators with our configuration file.

For example, as shown in the `authentication` field below, we have created an authentication chain with multiple authenticators, these authenticators will run in the order as they are in the configuration file.

```
# base.hocon

# Specific global authentication chain for all MQTT listeners
authentication = [
  ...
]

listeners.tcp.default {
  ...
  # Specific authentication chain for the specified MQTT listener
  authentication = [
    ...
  ]
}

gateway.stomp {
  ...
  # Specific global authenticator for all STOMP listeners
  authentication = {
    ...
  }

}
```

Different types of authenticators have different configuration item requirements. For more information, you may refer to the Configuration chapter.<!--后续插入到对应章节的超链接-->

### Configure Authentication via HTTP API

Compared with the configuration file, the HTTP API is more convenient to use and supports runtime updates, which can automatically synchronize configuration changes to the entire cluster.

You can manage EMQX authentication chains and authenticators via EMQX authentication API, for example, to create a global authenticator, or to update the configuration of a specific authenticator.

- `/api/v5/authentication`: API endpoint for managing global MQTT authentications;
- `/api/v5/gateway/{protocol}/authentication`: API endpoint for managing global authentication for other access protocols;
- `/api/v5/gateway/{protocol}/listeners/{listener_id}/authentication`: API endpoint for managing authentication of listeners for other access protocols;

#### Authenticator ID

To operate on a specific authenticator, you need to append an authenticator ID to the above endpoints, such as `/api/v5/authentication/{id}`. To facilitate maintenance, the ID here is not automatically generated by EMQX and returned by the API, but follows a set of predefined specifications:

```
<mechanism>:<backend>
```

or:

```
<mechanism>
```

For example,

1. `password_based:built_in_database`
2. `jwt`
3. `scram:built_in_database`

We have a similar set of conventions for the listener ID:

```bash
<transport_protocol>:<name>
```

The format of the gateway listener ID is to add the protocol name in front:

```bash
<protocol>:<transport_protocol>:<name>
```

Note that both authenticator IDs and listener IDs need to follow URL encoding conventions when they are used in URLs, for example, we need to replace `:` with `%3A`:

```bash
PUT /api/v5/authentication/password_based%3Abuilt_in_database
```

#### Data Operation API

For authentication using [built-in database](./mnesia.md) and [MQTT 5.0 enhanced authentication](./scram.md), EMQX provides HTTP API to manage authentication data, including the operations such as creating, updating, deleting, and listing data. For more information, see [Manage authentication data with HTTP API](./user_management.md).

For more detailed API requests and parameters, see [HTTP API](../../api.md).
