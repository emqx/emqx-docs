# ネットワークとTLS

IoTシナリオにおけるエンドツーエンドの暗号化通信にはセキュリティが不可欠です。Secure Sockets Layer（SSL）およびTransport Layer Security（TLS）プロトコルは、ネットワーク通信においてデータ伝送の機密性を確保し、攻撃者による傍受や改ざんを防ぐために広く採用されています。SSL/TLS暗号化機能はトランスポート層でネットワーク接続を暗号化し、デジタル証明書を用いて通信当事者の認証を行い、安全な通信チャネルを確立します。

EMQXは、以下の場合にSSLおよびTLS暗号プロトコルを採用し、安全なネットワーク通信を実現しています。

- MQTTクライアントとEMQX間の接続確立時
- データベースなどの外部リソースへの接続時
- クラスター内の異なるEMQXノード間の通信時

EMQXは、片方向／双方向認証およびX.509証明書認証を含むSSL/TLS機能を包括的にサポートしています。

## クライアント接続のためのTLS

EMQXはMQTTクライアント接続に対してSSL/TLS暗号化をサポートしており、クライアントとブローカー間の安全で暗号化された通信を可能にします。TLSリスナーを設定することで、セキュリティ要件に応じて片方向認証（サーバー認証のみ）または双方向認証（mTLS）をサポートできます。

本章の[Enable SSL/TLS Connections](../../develop/tls/enable.md)セクションでは、ダッシュボードおよび設定ファイルを用いたMQTTクライアント向けTLSリスナーの設定手順を段階的に解説しています。

ハイブリッドTLS 1.3鍵交換およびML-DSA証明書認証については、[Enable Post-Quantum Cryptography for MQTT](./post-quantum-cryptography.md)をご参照ください。

### 証明書管理

EMQXはSSL/TLSにおける統一された証明書管理モデルを提供しており、証明書の取得、保存、管理、リスナーやその他TLS対応コンポーネント間での再利用方法をカバーしています。これには従来のパスベース証明書だけでなく、ライフサイクルを集中管理するマネージド証明書も含まれます。

EMQXにおける証明書の概念とワークフローの全体像については、[SSL/TLS Certificates](./tls-certificate.md)をご覧ください。

### 証明書検証および失効確認

TLSセキュリティをさらに強化するため、EMQXは証明書検証および失効確認をサポートしています。

- **CRLチェック**：証明書失効リストを用いて証明書が失効していないかを検証します。詳細は[CRL Check](../../develop/tls/crl.md)を参照してください。
- **OCSP Stapling**：オンライン証明書状態プロトコルを用いて証明書の失効状態を確認します。詳細は[OCSP Stapling](../../develop/tls/ocsp.md)をご覧ください。

これらの機能はTLSリスナー設定時に有効化でき、侵害された証明書の使用を防止します。

### クライアント側TLSの例

[Client TLS](../../develop/tls/client-examples.md)セクションでは、SSL/TLSを用いてEMQXに安全に接続するためのMQTTクライアントコード例やサンプルプロジェクトを提供しています。クライアント証明書やTLSオプションの設定方法についても実践的なガイダンスがあります。

<a id="tls-for-external-resource-access"></a>

## 外部リソースアクセスのためのTLS

EMQXはHTTPベースの認証サービス、データベース、その他のデータ統合サービスなどの外部リソースアクセス時にもSSL/TLS暗号化をサポートしています。対応機能の設定時にダッシュボードから**Enable TLS**オプションをオンにすることでTLSを有効化できます。

### デフォルトの信頼済みCA証明書 <Badge text="6.3.3" />

`node.trusted_certs`設定オプションは、サポートされるアウトバウンドTLSクライアント向けのデフォルトCAバンドルを選択します。デフォルト値は`system_default`です。サポートされるクライアントが`verify_peer`を使用し、`cacertfile`や`cacerts`を明示的に設定しない場合、EMQXはこのバンドルを用いて外部サーバー証明書を検証します。

対応クライアントの詳細、`system_default`の解決方法、カスタムCAバンドルの設定方法については、[Trusted CA Certificates for Outbound TLS](./tls-certificate.md#trusted-ca-certificates-for-outbound-tls)をご参照ください。

### ダッシュボードでのTLS設定オプション

TLSを有効化すると、以下のオプションが利用可能になります。

- **TLS Verify**：外部リソースのサーバー証明書を検証するかどうかを制御します。有効化するとEMQXはサーバーの証明書チェーンを検証します。
- **Middle Box Compatibility Mode**：TLS 1.3接続の互換モードを有効にします。一部のネットワークミドルボックスは標準のTLS 1.3ハンドシェイクを正しく処理できない場合があります。このオプションを有効にすると、EMQXはTLS 1.3ハンドシェイクをTLS 1.2に類似した形に調整し、接続成功率を向上させます。
- **SNI**：Server Name Indication。TLSハンドシェイク時にサーバーのドメイン名と証明書が一致するかどうかを検証します。空欄の場合はホスト名検証を行いません。
- **Certificate Source**：クライアント証明書の提供方法を指定します。
  - **Enter Manually**：証明書の内容やファイルを直接入力します。
  - **Select from Managed Certs**：EMQXで集中管理されている既存の証明書バンドルを参照します（EMQX 6.1以降）。証明書の再利用やローテーションを簡素化できます。証明書バンドルの作成・管理については[Managed Certificates](./tls-certificate.md#managed-certificates)をご覧ください。
- **TLS Cert / TLS Key**：外部サーバーがクライアント証明書を検証する場合（双方向TLS）に必要です。
- **CA Cert**：外部サーバー証明書の検証に使用するCA証明書を指定します。`node.trusted_certs`をサポートするクライアントでは任意です。**TLS Verify**が有効かつこの項目が空の場合、EMQXは`node.trusted_certs`で選択されたCAバンドルを使用します。サポートしないクライアントは該当リソースのCA証明書要件に従ってください。

<img src="./assets/enable-TLS-dashboard.png" alt="TLS有効化ダッシュボード" style="zoom:50%;" />

### 設定ファイルによるTLS設定

外部リソースアクセスのTLSは、設定ファイルの対応する`ssl`オプションを設定することでも有効化できます。例えばHTTPベースの認証バックエンドを設定する場合は以下のようになります。

```hocon
authentication {
  url = "https://127.0.0.1:8080"
  backend = "http"

  ...

  ssl {
    enable = true
    cacertfile = "etc/certs/cacert.pem"
    certfile = "etc/certs/cert.pem"
    keyfile = "etc/certs/key.pem"
    verify = verify_peer
  }
}
```

**SSL設定項目**：

- **`enable`**：外部リソースへのアウトバウンド接続に対してSSL/TLSを有効化します。
- **`cacertfile`**：HTTPサーバー証明書の検証に使用するCA証明書を含むPEM形式ファイルのパス。サポートされるアウトバウンドTLSクライアントでは、`system_default`を指定して`node.trusted_certs`で選択されたCAバンドルを使用することも可能です。
- **`certfile`**：クライアントが提示するSSL/TLS証明書チェーンを含むPEM形式ファイルのパス。証明書がルートCAから直接発行されていない場合、中間CA証明書をクライアント証明書の後に連結して完全なチェーンを形成する必要があります。
- **`keyfile`**：`certfile`で指定したクライアント証明書に対応するPEM形式の秘密鍵ファイルのパス。
- **`verify`**：サーバー証明書検証の挙動を制御します。
  - **`verify_peer`**：サーバーの証明書チェーンを検証します。
  - **`verify_none`**：サーバー証明書を検証しません。

`verify`を`verify_peer`に設定し`cacertfile`を省略した場合、EMQXは`node.trusted_certs`で選択されたCAバンドルを使用します。外部サーバーがデフォルトバンドルに含まれないプライベートCAを使用する場合は、`cacertfile`を設定してください。

マネージド証明書はリスナーと同様の証明書管理モデルに従い、設定ファイル内で外部リソース向けにも参照可能です。設定オプションの詳細は[Enable SSL/TLS with One-Way Authentication](../../develop/tls/enable.md#enable-server-authentication)をご覧ください。

## ノード間通信のためのTLS

クラスター接続におけるSSL/TLS有効化手順は本章では扱っておらず、詳細は[Cluster Security](../cluster/security.md)をご参照ください。

## IPv6サポート

EMQXはクライアント接続、ダッシュボード、ノード間クラスター通信、および外部サービスへのアウトバウンド接続に対してIPv6を完全にサポートしています。設定の詳細は[IPv6](./ipv6.md)をご覧ください。
