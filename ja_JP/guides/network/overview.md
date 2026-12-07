# ネットワークとTLS

IoTシナリオにおけるエンドツーエンドの暗号化通信にはセキュリティが不可欠です。Secure Sockets Layer（SSL）およびTransport Layer Security（TLS）プロトコルは、データ通信の機密性を確保し、攻撃者による傍受や改ざんを防ぐためにネットワーク通信で広く採用されています。SSL/TLS暗号化機能はトランスポート層でネットワーク接続を暗号化し、デジタル証明書を用いて通信当事者の認証と安全な通信チャネルの確立を行います。

EMQXは以下の場合に安全なネットワーク通信を確保するためにSSLおよびTLS暗号プロトコルを採用しています。

- MQTTクライアントとEMQX間の接続確立時
- データベースなど外部リソースへの接続時
- クラスター内の異なるEMQXノード間の通信時

EMQXは一方向／双方向認証やX.509証明書認証を含むSSL/TLS機能を包括的にサポートしています。

## クライアント接続のTLS

本章の[Enable SSL/TLS Connection](./emqx-mqtt-tls.md)では、MQTTクライアントとEMQX間でのSSL/TLS接続の有効化方法を詳しく解説しています。[Obtain SSL/TLS Certificates](./tls-certificate.md)ページでは自己署名証明書の作成手順を案内しています。SSL/TLSを有効化した上でさらにセキュリティを強化するために、証明書検証用の[CRLチェック](./crl.md)やSSL/TLS証明書の失効状態確認のための[OCSPスタップリング](./ocsp.md)も有効にできます。[Client TLS](./mqtt-client-tls.md)セクションにはサンプルのMQTTクライアントコードとプロジェクトがあり、TLSの利用ガイドも含まれています。

## 外部リソースアクセスのTLS

EMQXは外部リソースにアクセスする際にもTLSを有効化するオプションを提供しています。たとえば、HTTPS経由でのWebサーバーアクセスによるパスワード認証や、データ統合のためのデータベース接続時などです。EMQXダッシュボードでこれらの機能を設定する際に、**Enable TLS** をオンにできます。

- **SNI**（Server Name Indication）はサーバーのドメイン名と証明書が一致するかどうかを示します。null値は検証なしを意味します。
- サーバーがクライアント証明書の検証を必要とする場合、**TLS Cert** と **TLS Key** の入力が必須です。
- **TLS Verify** を有効にした場合、統合でカスタムCAによるサーバー証明書検証が必要なら、**CA Cert** に適切な証明書を指定してください。

Hackney HTTPクライアントはカスタムCA設定なしでサーバー証明書を検証する際、EMQXにバンドルされたCAトラストストアを使用します。EMQX 5.10.6ではこのストアを2026年10月20日時点のMozilla CAセットに更新しています。トラストアンカーはリリース間で変わることがあります。`cacertfile`を使ってプライベートCAや固定トラストストアを選択するサポートは統合によります。

::: tip 注意事項

EMQX 6.3.3以降にアップグレードすると、Hackney HTTPクライアントはカスタムCA設定なしでサーバー証明書を検証する際に、`node.trusted_certs`で設定されたCAトラストストアを使用します。この設定はデフォルトでシステムのCAトラストストアを指します。

:::

<img src="./assets/enable-TLS-dashboard.png" alt="TLS有効化ダッシュボード" style="zoom:50%;" />

また、設定ファイルで機能を構成する際に`ssl`オプションを追加することも可能です。たとえば、設定ファイルで`authentication`グループを以下のように設定できます。

```bash
authentication {
  url = "https://127.0.0.1:8080"
  backend = "http"

  ...

  ssl {
    enable = true
    # HTTPクライアントがHTTPサーバーの真正性を検証するために使用する信頼されたCA（認証局）証明書を含むPEM形式ファイル。
    cacertfile = "etc/certs/cacert.pem"
    # HTTPクライアントが送信するSSL/TLS証明書チェーンを含むPEM形式ファイル。証明書がルートCAから直接発行されていない場合、中間CA証明書をリスナー証明書の後に連結してチェーンを形成する必要があります。
    certfile = "etc/certs/cert.pem"
    # 証明書に対応する秘密鍵を含むPEM形式ファイル
    keyfile = "etc/certs/key.pem"
    ## サーバーの証明書チェーンの真正性を検証する場合は'verify_peer'、そうでなければ'verify_none'を設定
    verify = verify_peer
  }
}
```

## ノード間通信のTLS

クラスター接続におけるSSL/TLSの有効化方法については本章では扱っていません。詳細は[Cluster Security](../cluster/security.md)を参照してください。
