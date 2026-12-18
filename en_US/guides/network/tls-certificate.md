# SSL/TLS Certificates

SSL/TLS certificates are a core part of EMQX’s security architecture. They provide authentication, encryption, and data integrity for network communication. In EMQX, SSL/TLS certificates are required for establishing secure connections for the following scenarios:

- MQTT connections over TLS (MQTTS)
- MQTT connections over WebSocket Secure (WSS)
- HTTPS services and Dashboard access
- TLS-enabled external connections (for example, data integrations)

Starting from EMQX 6.1, certificates are treated as reusable resources rather than simple file paths. EMQX supports two certificate management approaches:

1. Path-based certificates (traditional): certificates referenced directly by file paths in configuration.
2. Managed certificates (EMQX 6.1+): certificates managed as reusable resources and referenced by name.

Both approaches use standard PEM-encoded files and are fully compatible with EMQX’s SSL/TLS implementation.

This page covers the following topics:

- Obtaining SSL/TLS certificates
- Managing certificates in EMQX
- Supporting multiple certificates
- Updating SSL/TLS Certificates
- Configuring trusted CA certificates for outbound TLS

## Obtain SSL/TLS Certificates

Before certificates can be used by EMQX, they must be obtained from a trusted source. The method you choose depends on your environment and security requirements.

### Options for Obtaining Certificates

You can obtain TLS certificates in the following ways:

- **Self-signed certificates**

    Certificates issued by your own Certificate Authority (CA). These are recommended only for testing or controlled environments, as they are not trusted by default.

- **Apply for or purchase certificates issued by a trusted CA**

   Certificates obtained from a public or enterprise CA, such as:

   - [Let's Encrypt](https://letsencrypt.org/)
   - Cloud providers (for example, Huawei Cloud, Tencent Cloud)
   - Commercial CAs (for example, [DigiCert](https://www.digicert.com/))

   For production and enterprise deployments, certificates with OV or higher assurance levels are generally recommended.

<!-- **Automatic issuance using ACME**-->

<!--EMQX can automatically obtain and renew server certificates using the ACME protocol (for example, Let’s Encrypt).-->

### Create Self-Signed CA Certificates

Self-signed certificates are useful for testing, development, or private environments.

::: tip Prerequisite

[OpenSSL](https://www.openssl.org/) is installed.

:::

1. Run the following command to generate a key pair. The command will prompt you to enter a password to protect the key, which will be required for generating, issuing, and verifying the certificate. Keep the key and password secure.

   ```bash
   openssl genrsa -des3 -out rootCA.key 2048
   ```

2. Run the following command to generate a CA certificate using the private key from the key pair. The command will prompt you to set the certificate's Distinguished Name (DN).

   ```bash
   openssl req -x509 -new -nodes -key rootCA.key -sha256 -days 3650 -out rootCA.crt
   ```

### Issue Server Certificates

Use the CA certificate you just generated to issue a server certificate, which is used by EMQX listeners to prove their identity to clients. The server certificate is usually issued to the hostname, server name, or domain name (such as [www.emqx.com](https://www.emqx.com/en)). We need to use the CA key (rootCA.key), CA certificate (rootCA.crt), and server Certificate Signing Request (CSR) (server.csr) to generate the server certificate.

1. Run the following command to generate a key pair for the server certificate:

   ```bash
   openssl genrsa -out server.key 2048
   ```

2. Run the following command to create a CSR using the server key pair. After the CSR is signed by the CA root certificate private key, a certificate public key file can be generated and issued to the user. This command will also prompt you to set the Distinguished Name (DN) for the certificate.

   ```bash
   openssl req -new -key server.key -out server.csr
   ```

   The system will prompt the following information, with corresponding meanings explained as below:

   ```bash
   You are about to be asked to enter information that will be incorporated
   into your certificate request.
   What you are about to enter is what is called a Distinguished Name or a DN.
   There are quite a few fields but you can leave some blank
   For some fields there will be a default value,
   If you enter '.', the field will be left blank.
   -----
   Country Name (2 letter code) [AU]: # country/region
   State or Province Name (full name) [Some-State]: # state/province
   Locality Name (eg, city) []: # The city or locality
   Organization Name (eg, company) [Internet Widgets Pty Ltd]: # The full name of the organization (or company name), e.g. EMQ
   Organizational Unit Name (eg, section) []: # The name of the department or division within the organization，e.g. EMQX
   Common Name (e.g. server FQDN or YOUR name) []: # The fully-qualified domain name (FQDN) of the server that will use the certificate, e.g. mqtt.emqx.com
   ...
   ```

3. Use the server CSR to generate the server certificate and specify the validity period of the certificate, which is set to 365 days in this case:

   ```bash
   openssl x509 -req -in server.csr -CA rootCA.crt -CAkey rootCA.key -CAcreateserial -out server.crt -days 365
   ```

   You now have a set of certificates.

   ```bash
   .
   ├── rootCA.crt
   ├── rootCA.key
   ├── rootCA.srl
   ├── server.crt
   ├── server.csr
   └── server.key
   ```

### Issue Client Certificates

Client certificates are used for two-way (mutual) TLS authentication.

The steps are similar to issuing server certificates, except that:

- The Common Name (CN) should uniquely identify the client (for example, a username or client ID).
- The certificate is signed using the same CA certificate. Therefore, the client certificate can also be signed with the aforementioned CA certificate.

## Certificate Management in EMQX

After you obtain certificates, you can reference them in EMQX by file path or manage them as reusable certificate resources.

### Path-Based Certificates

Path-based certificates are configured by specifying explicit file paths in listener or connector SSL options, such as:

- `certfile`
- `keyfile`
- `cacertfile`

With path-based certificates:

- Certificate files are managed entirely by the user or external tooling.
- Listeners reference certificate files directly.
- Certificate updates typically involve replacing files on disk.

EMQX provides sample certificates in the `etc/certs` directory for testing purposes only.

Path-based certificates remain fully supported and are compatible with all EMQX versions.

### Managed Certificates

Starting from EMQX 6.1, EMQX introduces managed certificates, a centralized mechanism for managing TLS certificate files that can be reused across multiple components.

Managed certificates can be referenced and reused across multiple resources, including:

- MQTT SSL listeners
- WSS listeners
- HTTPS / Dashboard listeners
- TLS-enabled connectors (e.g., data integrations)

They can be created and managed via the Dashboard or REST API, and are stored on disk under the EMQX data directory: `data/certs2/`.

Internally, EMQX continues to use path-based PEM paths when interfacing with Erlang/OTP’s SSL library, ensuring:

- Full backward compatibility with existing TLS behavior
- Automatic certificate reload
- No listener or connector restart required when certificates are updated

#### Managed Certificate Bundle

A managed certificate bundle represents a logical set of TLS-related files, including:

- Server certificate
- Private key
- Optional CA certificates

Each bundle is identified by a name and an optional namespace, and can be referenced by multiple listeners or connectors.

Managed certificates are a reusable resource. Updating a managed certificate bundle automatically affects all listeners or connectors that reference it.

#### Certificate Format and File Structure

Managed certificates in EMQX continue to use PEM-encoded files, consistent with EMQX’s existing TLS certificate deployment approach.

Using PEM files provides several benefits:

- **Transparency**: Certificate files can be easily inspected and verified using standard tools such as `openssl`.
- **Compatibility**: PEM is natively supported by Erlang/OTP’s SSL library, which provides:
  - File-based certificate caching
  - Automatic reload of updated certificate files

##### Certificate File Structure

Each managed certificate bundle is stored on disk as a directory identified by its certificate name and namespace.

Examples:

```
mqtt.example.com
tenant1/certs1
```

A managed certificate bundle may contain the following files:

| File name          | Required | Description                                       |
| ------------------ | -------- | ------------------------------------------------- |
| `key.pem`          | Yes      | Private key                                       |
| `chain.pem`        | Yes      | Certificate chain. The root CA is optional.        |
| `ca.pem`           | Optional | CA certificate bundle used to verify peer certificates. |
| `key-password`     | Optional | Passphrase for the private key, if it is encrypted. |

##### Private Key File Permissions

Starting in EMQX 6.3.4, when you upload or replace a managed certificate bundle's `key.pem` or `key-password` file, EMQX sets the file mode to `0600` before writing the contents. Only the file owner can read and write the file. If EMQX cannot set the mode, the upload of that file fails. The certificate chain (`chain.pem`) and CA bundle (`ca.pem`) retain their default permission handling.

EMQX does not automatically correct the permissions of files written by an earlier release or files copied to a node when it joins a cluster. Run the following command on each node that needs its file permissions corrected. The node must be running EMQX 6.3.4 or later.

- When upgrading, run the command on each node after it finishes upgrading.
- When a node joins the cluster, run the command on that node after it finishes copying the managed certificate bundles.

```bash
emqx eval 'emqx_managed_certs:ensure_private_file_modes().'
```

The command sets the mode of private files in global and namespaced managed certificate bundles on the local node to `0600` as needed. It leaves certificate chain and CA bundle permissions unchanged and skips non-regular files and paths for which it cannot read file metadata.

- `ok` means no permission changes failed. Some files may have been skipped.
- `{error, ...}` means one or more permission changes failed. The result includes the file path and reason for each failure.

#### Multiple Certificates with SNI

When multiple managed certificate bundles are configured on the same listener, EMQX performs dynamic certificate selection based on Server Name Indication (SNI).

SNI is a TLS extension that allows a client to specify the hostname it is connecting to during the TLS handshake, before the secure connection is fully established.

##### How SNI Is Used

- Each managed certificate reference may optionally specify an `sni` value.
- During the TLS handshake:
  1. The client sends an SNI hostname.
  2. EMQX matches the SNI against configured certificate entries.
  3. If a match is found, the corresponding certificate bundle is used.
  4. If no match is found, the first certificate in the list is used as the default.

This mechanism allows a single listener to securely serve multiple domains or tenants using different TLS certificates on the same IP address and port.

##### Example

```hocon
listeners.ssl.default {
  bind = "0.0.0.0:8883"

  ssl_options {
    managed_certs = [
      {
        bundle_name = "default-cert"
        sni = "example.com"
      },
      {
        bundle_name = "example-cert-1"
        sni = "mqtt.example.com"
      }
    ]
  }
}
```

## Create and Manage Managed Certificate Bundles

This section covers the creation and management of managed certificate bundles using the Dashboard and REST API. Once created, the certificate bundle becomes available for selection and can be reused by multiple listeners or connectors.

### Create Certificate Bundles via Dashboard

You can create managed certificate bundles directly from the Dashboard.

1. Go to **Management** -> **Certificates**.

2. Click **+ Create**.

4. In the **Create Managed Certs** panel, provide the following information:

   - **Name** (required): A unique name for the managed certificate bundle.

   - **Namespace**: Controls whether the managed certificate bundle is created in the global namespace or a specific tenant namespace. 

     By default, the switch is off, and the bundle is created in the global (`global`) namespace. When enabled, you can select a tenant namespace and create the bundle within that namespace.

     - Global administrators can create certificate bundles in the `global` namespace or any tenant (non-global) namespace.
     - Namespace-scoped users can create certificate bundles only within their own namespace.

   - **TLS Cert** (required): The server certificate in PEM format. You can paste the certificate content directly or click **Select file** to upload a file. The certificate should include the complete certificate chain if required by clients.

   - **TLS Key** (required): The private key corresponding to the server certificate, in PEM format. You can paste the key content directly or upload a file.

   - **Key Password**: Optional. The passphrase for the private key, if the key is encrypted.

   - **CA Cert**: Optional. Certificate Authority certificates in PEM format. This is typically required when the certificate bundle is intended for:

     - two-way (mutual) TLS authentication, or
     - reuse by connectors that require CA certificates.

5. Click **Create** to save the managed certificate bundle.

### Manage Certificate Bundles via Dashboard

After a certificate bundle is created, it appears in the certificates list in the Dashboard, where you can view and manage all managed certificate bundles.

- Use the namespace drop-down at the top to switch between the global namespace and specific tenant (non-global) namespaces. The list updates automatically based on the selected namespace.
- Each certificate bundle is displayed with its **Name** and available **Actions**.

From this page, you can:

- View certificate bundles in the selected namespace.
- Edit a certificate bundle to update certificate contents, private keys, or CA certificates.
- Delete a certificate bundle that is no longer needed.

#### Delete a Certificate Bundle

Starting from EMQX 6.1.4, a certificate bundle cannot be deleted while it is referenced by any configuration.

1. Click **Delete**. The **Confirm Delete?** dialog opens.
2. Click **Cancel** to close the dialog without deleting the certificate bundle, or click **Confirm** to proceed.
3. After you click **Confirm**, one of the following occurs:
   - If no dependencies are found, the certificate bundle is deleted.
   - If one or more configurations depend on the bundle, the deletion is refused. The **Bundle In Use** dialog lists the configurations that reference the bundle. Click **Go to Page** to update or delete these configurations before trying again, or click **Cancel** to close the dialog without deleting the certificate bundle.

Managed certificate bundles are stored on disk and automatically reloaded by EMQX. Updating a managed certificate does not require restarting EMQX.

![certificate_bundle_list](./assets/certificate_bundle_list.png)

### Manage Certificate Bundles via REST API

In addition to the Dashboard, EMQX provides an REST API for managing TLS certificate files. Managed certificates created via the API are identical to those created via the Dashboard and can be referenced by listeners and connectors in the same way.

#### Upload Certificate Files

To create or update a managed certificate bundle, send a POST request to the endpoint for its namespace.

- Global namespace: `POST /api/v5/certs/global/name/:name`
- A specific managed namespace: `POST /api/v5/certs/ns/:namespace/name/:name`

Include at least one of the following fields in a JSON or `multipart/form-data` request body.

| Request Field | Contents |
| --- | --- |
| `chain` | One or more PEM-encoded X.509 certificates forming the certificate chain. The root CA is optional. |
| `ca` | One or more PEM-encoded X.509 CA certificates used to verify the peer certificate. |
| `key` | Exactly one PEM private key. |
| `key_password` | The passphrase used to decrypt an encrypted private key. Provide it as plain text. |

Omit `acc_key` unless the bundle is intended for the ACME plugin.

Starting in EMQX 6.3.4, if you upload an encrypted private key with a non-empty `key_password` in the same request, EMQX attempts to decrypt the key. If you omit the field or send an empty string, EMQX skips decryption. You can upload the encrypted key first and send its passphrase separately. When you send the passphrase separately, EMQX does not check it against the stored key.

Before uploading, verify that the private key matches the leaf certificate in the chain. The upload API does not check whether they match. A mismatch can cause TLS handshake failures.

Use OpenSSL to compare the SHA-256 hashes of the two public keys. In this example, `cert.pem` contains the leaf certificate and `key.pem` contains the private key. Both commands must succeed and produce the same hash.

```bash
openssl x509 -in cert.pem -noout -pubkey | openssl sha256
openssl pkey -in key.pem -pubout | openssl sha256
```

The following example uploads a certificate chain and its unencrypted private key to the global namespace. Run the command from the directory containing `chain.pem` and `key.pem`. Set `EMQX_API_KEY` to an API key with permission to manage the bundle and `EMQX_API_SECRET` to the corresponding secret. Replace the host and port if needed.

```bash
curl --request POST --user "$EMQX_API_KEY:$EMQX_API_SECRET" \
  --form 'chain=@chain.pem' \
  --form 'key=@key.pem' \
  'http://localhost:18083/api/v5/certs/global/name/my-bundle'
```

A successful upload returns HTTP `204 No Content`.

Starting in EMQX 6.3.4, EMQX validates the submitted certificate and private key files before writing any files from the request. For `chain` and `ca`, each PEM entry must decode as an X.509 certificate. If a file fails validation, the API returns HTTP `400 Bad Request` and leaves the bundle unchanged. The error message reports the file type and the reason, without including the uploaded contents.

#### List Certificate Bundles

List managed certificate bundles in a namespace:

```
GET /certs/ns/:namespace/list
```

List managed certificate bundles in the global namespace:

```
GET /certs/global/list
```

#### Delete Certificate Bundles

Starting from EMQX 6.1.4, EMQX refuses to delete a managed certificate bundle or an individual file in the bundle while any configuration across all namespaces references the bundle. The request returns a `400 BAD_REQUEST` error.

Delete an entire managed certificate bundle from a namespace:

```text
DELETE /certs/ns/:namespace/name/:name
```

Delete an entire managed certificate bundle from the global namespace:

```text
DELETE /certs/global/name/:name
```

To delete an individual file within a bundle, use the same endpoint and specify the file with the `kind` query parameter. The dependency check applies to both the entire bundle and individual files.

The `force_delete` query parameter is no longer part of the API schema and cannot bypass the dependency check. If an existing client sends `force_delete=true`, EMQX ignores the parameter and processes the request as a regular deletion request.

When the deletion is blocked, the `400` response body includes a `referencing_configs` field that identifies which configurations are referencing the bundle, grouped by namespace. For example:

```json
{
  "code": "BAD_REQUEST",
  "message": "Cannot delete file or bundle while configurations are depending on it",
  "referencing_configs": {
    "global": [
      ["connectors", "http", "my-connector"]
    ]
  }
}
```

Before retrying the deletion, update or delete every configuration listed in `referencing_configs` so that it no longer references the bundle.

<!--## Automatic Certificate Issuance with ACME (Managed Certificates)

EMQX supports automatic issuance and renewal of server-side TLS certificates through the ACME protocol (for example, Let’s Encrypt). This feature is optional and is intended for deployments where clients connect directly to EMQX over TLS using publicly accessible domain names. It is not suitable when TLS is terminated by a load balancer or when only private or internal hostnames are used.

ACME is enabled and configured by an EMQX administrator via configuration files. It cannot be enabled through the Dashboard and is not available to namespace-scoped users.

ACME applies only to server certificates used by MQTTS, HTTPS/Dashboard, and WSS listeners and does not apply to client certificates.

### How ACME Works with Managed Certificates

ACME integrates directly with managed certificates.

When ACME is enabled:

1. EMQX acts as an ACME client and requests certificates from the configured ACME CA.
2. Certificates are automatically renewed before expiration. 
3. The generated files are written into the managed certificates directory. The bundle contains:
   - `key.pem`
   - `chain.pem`
   - `acc-key.pem` (if applicable)
4. EMQX automatically creates a managed certificate bundle.

ACME-issued certificates behave exactly the same as manually uploaded managed certificates. Users only need to select or reference the generated managed certificate bundle when configuring listeners; no manual certificate upload is required.

### Enable ACME via Configuration File

This operation requires:

- Access to the EMQX host
- Permission to modify EMQX configuration files
- Administrative control over the deployment

Example configuration:

```hocon
## ACME CA directory URL (for example, Let's Encrypt)
acme.directory_url = "https://acme-v02.api.letsencrypt.org/directory"

## Contact email for ACME account registration
acme.contact_email = "admin@example.com"

## Domains to be included in the certificate
## Domain ownership is verified using the HTTP-01 challenge
acme.domains = ["mqtt1.example.com", "mqtt2.example.com"]

## Directory for storing issued certificates
## This directory is integrated with managed certificates
acme.cert_dir = "${EMQX_MANAGED_CERTS_DIR}"
```

-->

## Update SSL/TLS Certificates

SSL/TLS certificates must be updated before they expire to maintain secure connections. How certificates are updated in EMQX depends on the certificate management method in use.

### Update Path-Based Certificates

Path-based certificates are referenced directly by file paths in configuration (for example, `certfile`, `keyfile`, and `cacertfile`).

To update path-based certificates:

1. Replace the existing certificate files in the `./etc` or `/etc/emqx/etc` directory with the new certificate, key, or CA files.
2. Ensure the file paths referenced in the configuration remain unchanged.

EMQX automatically reloads updated certificate files:

- Certificate files are checked and reloaded periodically.
- By default, certificates are reloaded every 120 seconds.
- No listener restart is required in most cases.

### Update Managed Certificates

Managed certificates are updated by modifying the certificate bundle.

To update a managed certificate, upload a new certificate, private key, or CA certificate to the existing managed certificate bundle using the Dashboard, or the Managed Certificates API.

Once the bundle is updated:

- All listeners and TLS-enabled components that reference the managed certificate automatically use the updated certificate.
- No listener restart or EMQX restart is required.

Managed certificates are designed to be reusable. Updating a bundle affects all resources that reference it.

<!--### Automatic Renewal with ACME (Managed Certificates Only)

For managed certificates issued using ACME:

- EMQX automatically renews certificates before expiration.
- Renewed certificate files are written to the managed certificates directory.
- The corresponding managed certificate bundle is updated automatically.

After ACME is enabled and configured:

- No manual certificate upload is required.
- Listeners continue to reference the same managed certificate bundle.
- Certificate rotation occurs without service interruption.-->

## Trusted CA Certificates for Outbound TLS <Badge text="6.3.3" />

The `node.trusted_certs` configuration option selects the default CA bundle for supported outbound TLS clients. Its default value, `system_default`, uses the operating system CA bundle. You can also configure a custom CA bundle in PEM format.

### How Clients Use the Default CA Bundle

EMQX automatically uses the default CA bundle when an outbound client verifies the server with `verify_peer` and does not explicitly configure `cacertfile` or `cacerts`. An explicitly configured CA certificate, including one supplied by a managed certificate bundle, takes precedence. Connections that use `verify_none` do not automatically use the default bundle.

An outbound TLS client can also set `cacertfile = system_default` to use the CA bundle selected by `node.trusted_certs`. Listeners do not accept `system_default` as a `cacertfile` value.

### Supported Clients

| Usage | Clients |
| --- | --- |
| Automatically use `node.trusted_certs` when `verify_peer` is enabled and neither `cacertfile` nor `cacerts` is configured | The built-in HTTP client used by AI Completion, ClickHouse, OpenTSDB, TDengine, Tablestore, HTTP authentication and authorization, and S3; the HTTP connector; and other clients that use EMQX's common TLS options |
| Use `node.trusted_certs` only when `cacertfile = system_default` is explicitly configured | GreptimeDB and Datalayers Arrow Flight connectors |
| Do not support `node.trusted_certs` | DynamoDB and Kinesis |

### How EMQX Resolves `system_default`

At startup, each EMQX node selects the first readable CA bundle file from the locations checked by Erlang/OTP. For example, EMQX checks `/etc/ssl/certs/ca-certificates.crt` on Debian and Ubuntu and `/etc/pki/tls/certs/ca-bundle.crt` on RHEL. If no CA bundle file is found, EMQX logs a `system_ca_bundle_file_not_found` warning. Clients that can load CA certificates directly from the operating system fall back to their own CA-loading mechanism. Other outbound TLS connections can fail because no CA bundle file is available.

For Docker deployments, see [Trusted CA Bundle](../../get-started/deploy/install-docker.md#trusted-ca-bundle) for how the official image provides the system CA bundle.

### Configure a Custom CA Bundle

To use a custom CA bundle, set `node.trusted_certs` in `etc/emqx.conf` before starting EMQX:

```hocon
node.trusted_certs = "file:///absolute/path/to/ca-bundle.pem"
```

The path must be absolute, and the file must exist and be readable by the user that runs EMQX. In a cluster, the file must be available at the same path on every node because EMQX does not copy it between nodes. EMQX reloads the CA bundle after its contents change, so replacing the file at the same path does not require an EMQX restart.

## Next Steps

Once you obtain the SSL/TLS certificates, you can enable the client's SSL/TLS connections.

- [Enable SSL/TLS Connections](../../develop/tls/enable.md)
