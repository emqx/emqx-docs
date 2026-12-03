# Enable SSL/TLS Connections

EMQX can establish secure connections via SSL/TLS when accepting the access of an MQTT Client. The SSL/TLS encryption functionality encrypts network connections at the transport layer, enhancing the security of communication data while ensuring its integrity.

This page introduces the functionalities and advantages of the SSL/TLS connection and how to establish an SSL/TLS connection between the client and EMQX.

## Safety Benefits

Enabling SSL/TLS connection provides the following safety benefits:

1. **Strong Authentication**: Both communicating parties will verify each other's identities by checking the X.509 digital certificate held by the other party. These types of digital certificates are usually issued by trusted Certificate Authorities (CAs) and cannot be forged.
2. **Confidentiality**: Each session will be encrypted using the session key negotiated by both parties. No third party can know the communication content, so even if the session key is compromised, it does not affect the security of other sessions.
3. **Integrity**: The possibility of data being tampered with in encrypted communication is extremely low.

## Two Usage Modes

You can enable SSL/TLS-encrypted connections for all connections, including the MQTT connection, to ensure the security of access and message transmission. For client SSL/TLS connections, you can choose one of the following two modes based on your usage scenario:

| Usage Mode                                                   | Advantages                                                   | Disadvantages                                                |
| ------------------------------------------------------------ | ------------------------------------------------------------ | ------------------------------------------------------------ |
| Directly establish an SSL/TLS connection between the client and EMQX. | Easy to use, no additional components required               | It will increase EMQX's resource consumption, and if the number of connections is huge, it may lead to high CPU and memory consumption. |
| Terminate TLS connection through a proxy or load balancer.   | No impact on EMQX performance, and provides load balancing capabilities. | Only a few cloud vendors' load balancers support TCP SSL/TLS termination. In addition, users need to deploy software such as HAProxy themselves. |

For information on how to terminate TLS connections through a proxy or load balancer, refer to [Cluster Load Balancing](../cluster/lb.md).

## One-Way/Two-Way Authentication

EMQX provides comprehensive SSL/TLS capability support, enabling both one-way and two-way client/server mutual trust authentication through X.509 certificates:

| Authentication Method  | Description                                                  | Verification Method                                          | Pros and Cons                                                |
| ---------------------- | ------------------------------------------------------------ | ------------------------------------------------------------ | ------------------------------------------------------------ |
| One-way Authentication | The client verifies the server's identity, but the server does not verify the client's identity. | Clients typically do not need to provide a certificate, and only need to verify that the server's certificate is issued by a trusted Certificate Authority (CA). | Can only ensure the confidentiality and integrity of communication data, but cannot guarantee the identity of the communication parties. |
| Two-way Authentication | Both the server and client mutually verify each other's identity. | Requires issuing certificates for each device, the server verifies the client's certificate to confirm its legitimacy. | Ensures mutual trust between the server and client, and prevents man-in-the-middle attacks. |

## SSL/TLS Certificates

Before enabling SSL/TLS, you must prepare SSL/TLS certificates for authenticating and securing connections.

EMQX supports both traditional path-based certificates and managed certificates (EMQX 6.1+), which provide centralized management, reuse across listeners and connectors.

For a complete guide on obtaining, managing, and using SSL/TLS certificates in EMQX, see [SSL/TLS Certificates](./tls-certificate.md).

## Enable SSL/TLS with One-Way Authentication

By default, EMQX enables an SSL/TLS listener on port `8883` and configures it for one-way authentication, where the client verifies the server certificate, but the server does not verify the client's certificate.

You can configure the SSL/TLS listener via the Dashboard or via the configuration file. In both cases, EMQX supports two certificate provisioning methods:

- Path-based certificates (traditional PEM files): certificates referenced directly by file paths in configuration.
- Managed certificates (introduced in EMQX 6.1): certificates managed as reusable resources and referenced by name.

Choose the method that best fits your deployment and operational model.

### Enable via Dashboard

1. Go to **Management** -> **Listeners**.

2. Click the SSL listener named **default** to open the **Edit Listener** page.

3. Configure the following SSL/TLS settings:

   - **Verify Peer**: Disabled by default for one-way authentication. When disabled, EMQX does not verify client certificates.
   
   - **Force Verify Peer Certificate**: Only applicable when **Verify Peer** is enabled. For one-way authentication, this option should remain disabled.
   
   - **Session Tickets**: Enable TLS 1.3 session resumption. Clients can reuse a previously established TLS session during reconnection by presenting encrypted session tickets issued by the server, avoiding a full TLS handshake and reducing latency and CPU usage.
   
     - **`disabled`**: Disable session tickets (default). A full TLS handshake is performed for every connection.
     - **`stateless`**: Enable stateless session tickets. The server does not store session state, improving reconnection performance. TLS client certificate information is not available after session resumption, making this option suitable when certificate-based authentication or authorization is not required.
     - **`stateless_with_cert`**: Enable stateless session tickets with certificate information included. Certificate information remains available after session resumption, suitable for certificate-based authentication (such as mTLS), but with slightly increased network bandwidth usage.
   
     ::: tip Note
   
     To generate session tickets, you must configure the node-level option `node.tls_stateless_tickets_seed` with a non-empty string value (for example, `node.tls_stateless_tickets_seed = "averysecuresecret"`). If session tickets are enabled on the listener but this option is not configured, session tickets will not be generated.
   
     Session tickets are supported only with TLS 1.3 and only in stateless mode to ensure scalability in clustered environments. EMQX does not support stateful session resumption for TLS 1.2.
   
     EMQX also does not support client early data (0-RTT). Clients must wait until the TLS handshake is complete before sending MQTT data.
   
     :::
   - **Certificate Source**: Choose how server certificates are provided:
   
     - **Enter Manually**: Use traditional path-based certificates. Configure the following fields:
   
       - **TLS Cert**: Path to the server certificate file.
       - **TLS Key**: Path to the private key file.
   
     - **Select from Managed Certs**: Use managed certificate bundles (EMQX 6.1+). Configure the following fields:
   
       - **Namespace**: The namespace where the managed certificate bundle is stored (default: `global`).
       - **Managed Cert Bundle Name**: Select an existing managed certificate bundle. To create a new bundle, click **Create Managed Certs**. For details, see [Create Certificate Bundles via Dashboard](./tls-certificate.md#create-certificate-bundles-via-dashboard).
       - **SNI** (optional): The Server Name Indication value used to match this certificate when multiple certificates are configured on the same listener.
   
       You can click the **+** button to add multiple managed certificate entries. 
   
       When multiple certificates are configured, EMQX selects the certificate dynamically based on the client’s SNI. If no SNI matches, the first certificate in the list is used as the default.
   
   - **SSL Versions**: All TLS/DTLS versions are supported. The default values are `tlsv1.3` and `tlsv1.2`. If PSK cipher suites are used for PSK authentication, make sure to configure `tlsv1.2` , `tlsv1.1` and `tlsv1` here. For more information on PSK authentication, see [Enable PSK Authentication](./psk-authentication.md).
   
   - **Cipher Suites**: Optional. Specify allowed cipher suites if required.
   
   - **CACert Depth**: The maximum allowed depth of the certificate chain. Default value: `10`.
   
   - **Key File Passphrase**: Password for the private key file, if encrypted. To load the password from a file rather than embedding it inline, use the form `file://<path-to-file>`; the file's content (with any trailing whitespace stripped) is then used as the password. When clustered, the file must exist on all EMQX nodes. See [Load Secrets from a File](../configuration/secret-from-file.md) for details.
   
   - **Enable OCSP Stapling**: Disabled by default. Enable this option if you need to check certificate revocation status via OCSP. See [OCSP Stapling](./ocsp.md).
   
   - **Enable CRL Check**: Disabled by default. Enable this option to verify whether certificates have been revoked. See [CRL Check](./crl.md).
   
4. After completing the configuration, click **Update** to apply the changes.

### Enable via Configuration File

You can also enable the SSL/TLS connection by modifying the `listeners.ssl.default` configuration group in the configuration file.

1. Place your private SSL/TLS certificate files in the `etc/certs` directory of EMQX.

2. Open the configuration file `base.hocon` (located in either the `./etc` or `/etc/emqx/etc` directory, depending on your installation method). 

3. Modify the `listeners.ssl.default` configuration group. 

   - If you use certificates stored as files on disk, replace the certificate files with your own. To enable one-way authentication, add `verify = verify_none`:

     ```hocon
     listeners.ssl.default {
       bind = "0.0.0.0:8883"
       
       ssl_options {
         cacertfile = "etc/certs/rootCAs.pem"
         certfile = "etc/certs/server-cert.pem"
         keyfile = "etc/certs/server-key.pem"
         
         verify = verify_none
         fail_if_no_peer_cert = true
       }
     }
     ```

     **Configuration details:**

     - **`cacertfile`**: Path to the PEM file containing trusted CA certificates used to verify client certificates. For one-way authentication, this file may be empty or contain no CA certificates.
     - **`certfile`**: Path to the PEM file containing the server’s SSL/TLS certificate chain. If the server certificate used by the listener is not issued directly by a root CA, append any intermediate CA certificates after the server certificate in `certfile` to form a complete chain.
     - **`keyfile`**: Path to the PEM file containing the private key corresponding to the server certificate.
     - **`verify`**: Controls whether EMQX verifies client certificates:
       - `verify_none`: Client certificates are not verified (one-way authentication).
       - `verify_peer`: Client certificates are verified (required for two-way authentication / mTLS).
     - **`fail_if_no_peer_cert`**: Determines handshake behavior when a client does not present a certificate:
       - `false`: Allows connections without a client certificate, and rejects the connection only if a certificate is presented but is invalid (one-way authentication).
       - `true`: Rejects connections if the client does not provide a certificate (required for mTLS).

   - If you use certificates managed centrally via EMQX and referenced by name, see the configuration examples below:

     > Managed certificate bundles must be created in advance via the Dashboard or HTTP API. The listener configuration only references existing managed certificates.

     **Example: referencing certificates in the global namespace**
     
     ```
     listeners.ssl.default {
       bind = "0.0.0.0:8883"
     
       ssl_options {
         managed_certs = [
           {
             bundle_name = "example-cert-1"
             sni  = "example.com"
           },
           {
             bundle_name = "example-cert-2"
             sni  = "api.example.com"
           }
         ]
     
         verify = verify_none
         fail_if_no_peer_cert = false
       }
     }
     ```
     
     > When referencing managed certificates in the global namespace, the `namespace` field must be omitted. The global namespace is used by default.
     
     **Example: referencing certificates in a non-global (tenant) namespace**
     
     ```
     listeners.ssl.default {
       bind = "0.0.0.0:8883"
     
       ssl_options {
         managed_certs = [
           {
             namespace = "tenant-a"
             bundle_name = "mqtt-cert"
             sni       = "mqtt.tenant-a.example.com"
           }
         ]
     
         verify = verify_none
         fail_if_no_peer_cert = false
       }
     }
     ```
     
     > When using managed certificates created in a non-global (tenant) namespace, the `namespace` field must be specified explicitly.
     
     When multiple managed certificates are configured:
     
     - EMQX selects the certificate based on the client’s SNI.
     - If no SNI match is found, the first certificate entry is used as the default.

4. Restart EMQX to apply the configuration.

After completing the SSL/TLS configuration, you can connect to EMQX using an MQTT client.

## Test Client Connection with One-way Authentication

You can use [MQTTX CLI](https://mqttx.app/cli) for testing. One-way authentication typically requires the client to provide a CA certificate, so the client can verify the server's identity:

```bash
mqttx sub -t 't/1' -h localhost -p 8883 \
  --protocol mqtts \
  --ca certs/rootCA.crt
```

If the server certificate Common Name (CN) does not match the server address specified by the client during connection, the following error will occur:

```bash
Error [ERR_TLS_CERT_ALTNAME_INVALID]: Hostname/IP does not match certificate's altnames: Host: localhost. is not cert's CN: Server
```

In this case, you can set the client certificate CN to match the server address, or ignore the certificate CN validation with the `--insecure` option:

```bash
mqttx sub -t 't/1' -h localhost -p 8883 \
  --protocol mqtts \
  --ca certs/rootCA.crt \
  --insecure
```

## Enable SSL/TLS with Two-Way Authentication

Two-way authentication is an extension of one-way authentication, where EMQX is further configured to verify client certificates, ensuring the legitimacy of the client's identity.

In addition to this, you will need to generate certificates for the client. For specific operations, refer to [Issue Client Certificates](./tls-certificate.md#issue-client-certificates).

For the Dashboard method, you can choose to **Enable** under **Verify Peer**, and configure the **Force Verify Peer Certificate** option to `true` to enforce two-way authentication.

You can also add the following configuration to the `listeners.ssl.default` configuration group in the configuration file:

```bash
listeners.ssl.default {
  ...
  ssl_options {
    ...
    # Peer verification enabled
    verify = verify_peer
    # Forced two-way authentication. If the client cannot provide a certificate, the SSL/TLS connection will be rejected.
    fail_if_no_peer_cert = true
  }
}
```

## Test Client Connection with Two-way Authentication

You can use [MQTTX CLI](https://mqttx.app/cli) for testing. In addition to providing a CA certificate, two-way authentication also requires the client to provide its own certificate:

```bash
mqttx sub -t 't/1' -h localhost -p 8883 \
  --protocol mqtts \
  --ca certs/rootCA.crt \
  --cert certs/client-0001.crt \
  --key certs/client-0001.key
```

If the server certificate CN does not match the server address specified by the client during the connection, the following error will occur:

```bash
Error [ERR_TLS_CERT_ALTNAME_INVALID]: Hostname/IP does not match certificate's altnames: Host: localhost. is not cert's CN: Server
```

In this case, you can set the client certificate CN to match the server address, or ignore the certificate CN validation with the `--insecure` option:

```bash
mqttx sub -t 't/1' -h localhost -p 8883 \
  --protocol mqtts \
  --ca certs/rootCA.crt \
  --cert certs/client-0001.crt \
  --key certs/client-0001.key \
  --insecure
```

## Use Post-Quantum Cryptography with MQTT

To protect MQTT traffic that could be recorded today and decrypted years later, use the TLS 1.3 group `X25519MLKEM768`. It combines classical X25519 key agreement with the post-quantum algorithm ML-KEM-768 to establish the session secret. You can use this group with RSA or ECDSA certificates and migrate certificate authentication to ML-DSA separately. See [RFC 10024](https://www.rfc-editor.org/rfc/rfc10024.html).

### Connect Directly to EMQX

1. The official `emqx/emqx-enterprise:6.3.3` Docker image supports `X25519MLKEM768`. To check your installation, run the following command on each EMQX 6.3 node that accepts MQTT over TLS. You can also [verify the TLS handshake](#verify-the-tls-handshake) from a client.

   ```bash
   emqx eval 'lists:member(x25519mlkem768, ssl:groups(default)).'
   ```

   A result of `true` means the node can negotiate the hybrid group directly. If it returns `false`, you can use the Docker image above or [terminate TLS at a load balancer that supports the group](#require-hybrid-key-exchange-at-a-load-balancer).

2. Use a listener that accepts TLS 1.3. The default SSL listener on port `8883` already does. To restrict it to TLS 1.3, set `listeners.ssl.default.ssl_options.versions = ["tlsv1.3"]` in `base.hocon` and restart the node. The listener's `ciphers` setting controls TLS record encryption.

   The default EMQX 6.3.3 listener selects classical `X25519` when a client sends key shares for both `X25519MLKEM768` and `X25519` in its TLS 1.3 `ClientHello`, even if the client lists the hybrid group first. If the client advertises both groups and sends only the hybrid key share, the listener selects `X25519MLKEM768`.

3. EMQX 6.3.3 has no MQTT listener setting to restrict TLS 1.3 key exchange groups. To require hybrid key exchange, configure each client to require TLS 1.3 and offer only `X25519MLKEM768`, or [enforce the group for all clients at a TLS-terminating load balancer](#require-hybrid-key-exchange-at-a-load-balancer).

### Require Hybrid Key Exchange with MQTT.js

Set `minVersion` to `TLSv1.3` and `ecdhCurve` to `X25519MLKEM768` to require hybrid key exchange. Node.js verifies the broker's certificate and hostname. If the broker cannot negotiate this group, the TLS handshake fails.

Check that `node -p process.versions.openssl` reports OpenSSL 3.5 or later, then install MQTT.js with `npm install mqtt@5`.

To run the example against your broker, save it as `publish.mjs`, replace the URL in `mqtt.connectAsync` with your listener's `mqtts://` URL, and run `node publish.mjs`. The script prints the topic when the broker acknowledges the QoS 1 message.

```javascript
import { randomUUID } from 'node:crypto'
import mqtt from 'mqtt'

const client = await mqtt.connectAsync('mqtts://broker.emqx.io:8883', {
  minVersion: 'TLSv1.3',
  ecdhCurve: 'X25519MLKEM768',
  reconnectPeriod: 0
})

try {
  const topic = `examples/pqc/${randomUUID()}`
  await client.publishAsync(topic, 'hello', { qos: 1 })
  console.log(`Broker acknowledged the publish to ${topic}`)
} finally {
  await client.endAsync()
}
```

### Authenticate Peers with ML-DSA Certificates

Every client connecting to a listener that presents only an ML-DSA-65 server certificate must support TLS 1.3 and be able to verify ML-DSA-65 signatures. For a mixed fleet, keep the existing RSA or ECDSA listener and deploy the ML-DSA certificate on a separate listener. Clients can negotiate `X25519MLKEM768` on the existing listener if both sides support the group.

Obtain an ML-DSA-65 server certificate and a CA chain that uses ML-DSA keys and signatures throughout. On an EMQX node that supports ML-DSA-65, set the listener's `ssl_options.certfile` to the PEM certificate chain and `ssl_options.keyfile` to the matching private key. Configure clients to trust the root CA. See [FIPS 204, the ML-DSA standard](https://csrc.nist.gov/pubs/fips/204/final).

For mutual TLS on your own listener, issue an ML-DSA-65 certificate to each device. Set the MQTT.js `cert` and `key` options to the device certificate and private key. On the listener, set `ssl_options.cacertfile` to the CA bundle for client certificates and enable mandatory client verification. See [Enable SSL/TLS with Two-Way Authentication](#enable-ssl-tls-with-two-way-authentication).

### Require Hybrid Key Exchange at a Load Balancer

With TLS passthrough, the client negotiates its group with EMQX. To require hybrid key exchange at the load balancer, terminate TLS there. For example, in an NGINX build with OpenSSL 3.5 or later, set the following directives in the `stream` server that listens on port `8883`. Replace its existing `ssl_protocols` directive. For the certificate and upstream configuration, see [Configure Reverse Proxy for MQTT SSL](../cluster/lb-nginx.md#configure-reverse-proxy-for-mqtt-ssl).

```nginx
ssl_protocols TLSv1.3;
ssl_ecdh_curve X25519MLKEM768;
```

Reload NGINX after validating its configuration with `nginx -t`. Clients that offer only classical groups will fail the handshake on this endpoint. TLS terminates at NGINX, so this setting protects the client-to-NGINX connection. Configure and verify TLS separately on the NGINX-to-EMQX connection if that link also requires protection.

### Verify the TLS Handshake

Use OpenSSL 3.5 or later to check whether a listener can negotiate `X25519MLKEM768`. To test your listener, use its hostname in `-connect`, `-servername`, and `-verify_hostname`, and include its port in `-connect`.

```bash
openssl s_client -connect broker.emqx.io:8883 -servername broker.emqx.io \
  -verify_hostname broker.emqx.io -verify_return_error \
  -tls1_3 -groups X25519MLKEM768 -brief -no_ign_eof </dev/null
```

The output for the example includes these lines.

```text
Protocol version: TLSv1.3
Verification: OK
Negotiated TLS1.3 group: X25519MLKEM768
```

For a private CA, add `-CAfile` with the path to your CA certificate. For mutual TLS, also supply the client certificate and key with `-cert` and `-key`. On an endpoint that requires hybrid key exchange, repeat the test with `-groups X25519` and confirm that the handshake fails.

To verify the server's ML-DSA-65 handshake signature, use its CA file and add `-sigalgs mldsa65` to the command. Look for `Signature type: mldsa65` in the same handshake. For mutual TLS, publish a QoS 1 message with the device certificate and confirm that the broker acknowledges it.

Before requiring the group across a fleet, test the larger handshake on representative devices and network links. Inventory certificate signatures, firmware signing, and hardware roots of trust alongside TLS key exchange. See [NIST IR 8547](https://csrc.nist.gov/pubs/ir/8547/final).

For U.S. National Security Systems, CNSA 2.0 specifies ML-KEM-1024 for key establishment and ML-DSA-87 for signatures. The `X25519MLKEM768` and ML-DSA-65 examples in this guide fall outside that profile. See the [CNSA 2.0 parameter table](https://www.nsa.gov/Portals/75/documents/CNSA%20Suite%20documents%2009-2026/CSI_CNSA_2.0_FAQ_.pdf#page=3) and the [NSA advisory on immediate actions](https://www.nsa.gov/Press-Room/Press-Releases-Statements/Press-Release-View/Article/4662430/nsa-advises-immediate-transition-to-post-quantum-cryptography-to-protect-nation/).
