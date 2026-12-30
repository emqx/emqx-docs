# Enable Post-Quantum Cryptography for MQTT

Post-quantum cryptography (PQC) helps protect MQTT data that must remain confidential for years against the risk of encrypted traffic being recorded today and decrypted in the future. This guide covers two complementary capabilities:

- **Hybrid key exchange**: Protects the long-term confidentiality of MQTT traffic. The TLS 1.3 group `X25519MLKEM768` combines classical X25519 key agreement with the post-quantum algorithm ML-KEM-768 to establish the session secret. See [RFC 10024](https://www.rfc-editor.org/rfc/rfc10024.html).
- **Post-quantum digital signatures**: Use ML-DSA certificates to authenticate TLS peers.

You can deploy these capabilities independently. For example, you can use hybrid key exchange with RSA or ECDSA certificates and migrate certificate authentication to ML-DSA separately.

## Connect Directly to EMQX

1. The official `emqx/emqx-enterprise:6.3.3` Docker image supports `X25519MLKEM768`. To check your installation, run the following command on each EMQX 6.3 node that accepts MQTT over TLS. You can also [verify the TLS handshake](#verify-the-tls-handshake) from a client.

   ```bash
   emqx eval 'lists:member(x25519mlkem768, ssl:groups(default)).'
   ```

   A result of `true` means the node can negotiate the hybrid group directly. If it returns `false`, you can use the Docker image above or [terminate TLS at a load balancer that supports the group](#require-hybrid-key-exchange-at-a-load-balancer).

2. Use a listener that accepts TLS 1.3. The default SSL listener on port `8883` already does. To restrict it to TLS 1.3, set `listeners.ssl.default.ssl_options.versions = ["tlsv1.3"]` in `base.hocon` and restart the node. The listener's `ciphers` setting controls TLS record encryption.

   The default EMQX 6.3.3 listener selects classical `X25519` when a client sends key shares for both `X25519MLKEM768` and `X25519` in its TLS 1.3 `ClientHello`, even if the client lists the hybrid group first. If the client advertises both groups and sends only the hybrid key share, the listener selects `X25519MLKEM768`.

3. EMQX 6.3.3 has no MQTT listener setting to restrict TLS 1.3 key exchange groups. To require hybrid key exchange, configure each client to require TLS 1.3 and offer only `X25519MLKEM768`, or [enforce the group for all clients at a TLS-terminating load balancer](#require-hybrid-key-exchange-at-a-load-balancer).

## Require Hybrid Key Exchange with MQTT.js

Set `minVersion` to `TLSv1.3` and `ecdhCurve` to `X25519MLKEM768` to require hybrid key exchange. Node.js verifies the broker's certificate and hostname. If the broker cannot negotiate this group, the TLS handshake fails.

Check that `node -p process.versions.openssl` reports OpenSSL 3.5 or later, then install MQTT.js with `npm install mqtt@5`.

To run the example against your broker, save it as `publish.mjs`, replace the URL in `mqtt.connectAsync` with your listener's `mqtts://` URL, and run `node publish.mjs`. The script prints its username, then prints the topic when the broker acknowledges the QoS 1 message.

```javascript
import { randomBytes, randomUUID } from 'node:crypto'
import mqtt from 'mqtt'

// broker.emqx.io gives each username its own topic space.
// Use this username in every client that should exchange messages with this one.
const username = `emqx-${randomBytes(8).toString('hex')}`
console.log(`Username: ${username}`)

const client = await mqtt.connectAsync('mqtts://broker.emqx.io:8883', {
  username,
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

## Require Hybrid Key Exchange at a Load Balancer

With TLS passthrough, the client negotiates its group with EMQX. To require hybrid key exchange at the load balancer, terminate TLS there. For example, in an NGINX build with OpenSSL 3.5 or later, set the following directives in the `stream` server that listens on port `8883`. Replace its existing `ssl_protocols` directive. For the certificate and upstream configuration, see [Configure Reverse Proxy for MQTT SSL](../cluster/lb-nginx.md#configure-reverse-proxy-for-mqtt-ssl).

```nginx
ssl_protocols TLSv1.3;
ssl_ecdh_curve X25519MLKEM768;
```

Reload NGINX after validating its configuration with `nginx -t`. Clients that offer only classical key exchange groups cannot complete the TLS handshake with this endpoint. TLS terminates at NGINX, so this setting protects the client-to-NGINX connection. Configure and verify TLS separately on the NGINX-to-EMQX connection if that link also requires protection.

## Inspect a Listener's Certificate Chain

Use OpenSSL 3.5 or later to inspect the chain your MQTT clients receive. If a load balancer terminates TLS, clients see the load balancer's chain.

1. Connect to the hostname and port your clients use. Replace `mqtt.example.com` and `8883` below. For a private CA, add `-CAfile root-ca.pem` with the CA certificate your clients trust. For mutual TLS, also add `-cert client.pem -key client.key`.

   ```bash
   broker_host=mqtt.example.com
   openssl s_client -connect "${broker_host}:8883" -servername "$broker_host" \
     -verify_hostname "$broker_host" -verify_return_error </dev/null
   ```

   To include a PEM copy of every certificate the listener sends, add `-showcerts`.

2. Under `Certificate chain`, inspect entry `0` (the server's leaf certificate) and each intermediate CA certificate. `PKEY` identifies the subject's public key algorithm. `sigalg` identifies the algorithm the issuer used to sign that certificate. This example shows a leaf with an ML-DSA-65 key that still relies on an ECDSA issuer.

   ```text
   a:PKEY: ML-DSA-65, 15616 (bit); sigalg: ecdsa-with-SHA256
   ```

3. Check the root CA's public key. Listeners usually omit the root, so use the root certificate from your client's trust store. To inspect the configured chain offline, run the same command with the PEM file named in the EMQX listener's `ssl_options.certfile`.

   ```bash
   openssl storeutl -certs -noout -text root-ca.pem |
     grep -E 'Issuer:|Subject:|Public Key Algorithm:|Signature Algorithm:'
   ```

For an all-ML-DSA authentication path, look for ML-DSA public keys from the leaf through the trusted root and ML-DSA issuer signatures on the leaf and every intermediate. A listener with an RSA or ECDSA certificate can still negotiate `X25519MLKEM768`. Check the negotiated group separately in [Verify the TLS Handshake](#verify-the-tls-handshake).

## Authenticate Peers with ML-DSA Certificates

Every client connecting to a listener that presents only an ML-DSA-65 server certificate must support TLS 1.3 and be able to verify ML-DSA-65 signatures. For a mixed fleet, keep the existing RSA or ECDSA listener and deploy the ML-DSA certificate on a separate listener. Clients can negotiate `X25519MLKEM768` on the existing listener if both sides support the group.

Obtain an ML-DSA-65 server certificate and a CA chain that uses ML-DSA keys and signatures throughout. On an EMQX node that supports ML-DSA-65, set the listener's `ssl_options.certfile` to the PEM certificate chain and `ssl_options.keyfile` to the matching private key. Configure clients to trust the root CA certificate. See [FIPS 204, the ML-DSA standard](https://csrc.nist.gov/pubs/fips/204/final).

To configure mutual TLS on your EMQX listener, issue an ML-DSA-65 certificate to each device. Set the MQTT.js `cert` and `key` options to the device certificate and private key. On the listener, set `ssl_options.cacertfile` to the CA bundle for client certificates and enable mandatory client verification. See [Enable SSL/TLS with Two-Way Authentication](../../develop/tls/enable.md#require-mutual-tls).

## Verify the TLS Handshake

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

## Plan a Post-Quantum Cryptography Migration

Hybrid key exchange increases the size of TLS handshake messages. Before requiring the group across a fleet, test handshake success rates and latency on representative devices and network links. Inventory certificate signatures, firmware signing, and hardware roots of trust alongside TLS key exchange. See [NIST IR 8547](https://csrc.nist.gov/pubs/ir/8547/final).

For U.S. National Security Systems, CNSA 2.0 specifies ML-KEM-1024 for key establishment and ML-DSA-87 for signatures. The `X25519MLKEM768` and ML-DSA-65 examples in this guide fall outside that profile. For the algorithm requirements, see the FAQ linked from the [NSA CNSA Suite page](https://www.nsa.gov/Resources/CNSA-Suite/).
