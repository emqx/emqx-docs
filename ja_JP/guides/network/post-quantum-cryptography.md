# MQTTでポスト量子暗号を有効化する

ポスト量子暗号（PQC）は、将来にわたって機密性を維持する必要があるMQTTデータを、現在の暗号化トラフィックの記録と将来の復号化のリスクから保護します。本ガイドでは、以下の2つの補完的な機能について説明します。

- **ハイブリッド鍵交換**：MQTTトラフィックの長期的な機密性を保護します。TLS 1.3のグループ `X25519MLKEM768` は、従来のX25519鍵共有とポスト量子アルゴリズムML-KEM-768を組み合わせてセッションシークレットを確立します。詳細は[RFC 10024](https://www.rfc-editor.org/rfc/rfc10024.html)をご参照ください。
- **ポスト量子デジタル署名**：ML-DSA証明書を使用してTLSピアの認証を行います。

これらの機能は独立して導入可能です。例えば、ハイブリッド鍵交換をRSAまたはECDSA証明書と組み合わせて使用し、証明書認証を別途ML-DSAに移行することができます。

## EMQXに直接接続する

1. 公式の `emqx/emqx-enterprise:6.3.3` Dockerイメージは `X25519MLKEM768` をサポートしています。TLS経由でMQTTを受け入れる各EMQX 6.3ノードで以下のコマンドを実行してインストールを確認してください。クライアントから[TLSハンドシェイクの検証](#verify-the-tls-handshake)も可能です。

   ```bash
   emqx eval 'lists:member(x25519mlkem768, ssl:groups(default)).'
   ```

   結果が `true` であれば、そのノードはハイブリッドグループのネゴシエーションが可能です。`false` の場合は、上記Dockerイメージを使用するか、[ハイブリッド鍵交換をサポートするロードバランサーでTLSを終端する](#require-hybrid-key-exchange-at-a-load-balancer)ことができます。

2. TLS 1.3を受け入れるリスナーを使用してください。デフォルトのポート `8883` のSSLリスナーはすでに対応しています。TLS 1.3に限定するには、`base.hocon` にて `listeners.ssl.default.ssl_options.versions = ["tlsv1.3"]` を設定し、ノードを再起動してください。リスナーの `ciphers` 設定はTLSレコードの暗号化を制御します。

   EMQX 6.3.3のデフォルトリスナーは、クライアントがTLS 1.3の `ClientHello` で `X25519MLKEM768` と `X25519` の両方の鍵共有を送信した場合、クライアントがハイブリッドグループを先にリストしていても従来の `X25519` を選択します。クライアントが両グループを広告し、ハイブリッド鍵共有のみを送信した場合は `X25519MLKEM768` が選択されます。

3. EMQX 6.3.3にはTLS 1.3の鍵交換グループを制限するMQTTリスナー設定がありません。ハイブリッド鍵交換を必須にするには、各クライアントをTLS 1.3必須かつ `X25519MLKEM768` のみを提供するよう設定するか、[TLS終端ロードバランサーで全クライアントに対してグループを強制する](#require-hybrid-key-exchange-at-a-load-balancer)必要があります。

## MQTT.jsでハイブリッド鍵交換を必須にする

`minVersion` を `TLSv1.3` に、`ecdhCurve` を `X25519MLKEM768` に設定してハイブリッド鍵交換を必須にします。Node.jsはブローカーの証明書とホスト名を検証します。ブローカーがこのグループでネゴシエーションできない場合、TLSハンドシェイクは失敗します。

`node -p process.versions.openssl` でOpenSSL 3.5以降が報告されることを確認し、`npm install mqtt@5` でMQTT.jsをインストールしてください。

以下の例を `publish.mjs` として保存し、`mqtt.connectAsync` のURLをリスナーの `mqtts://` URLに置き換えてから `node publish.mjs` を実行します。スクリプトはQoS 1メッセージのブローカーからのアックを受け取るとトピックを表示します。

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

## ロードバランサーでハイブリッド鍵交換を必須にする

TLSパススルーの場合、クライアントはEMQXとグループをネゴシエートします。ロードバランサーでハイブリッド鍵交換を必須にするには、そこでTLSを終端してください。例えば、OpenSSL 3.5以降を使用したNGINXビルドでは、ポート `8883` で待ち受ける `stream` サーバーに以下のディレクティブを設定し、既存の `ssl_protocols` を置き換えます。証明書とアップストリーム設定は[MQTT SSL用リバースプロキシの設定](../cluster/lb-nginx.md#configure-reverse-proxy-for-mqtt-ssl)を参照してください。

```nginx
ssl_protocols TLSv1.3;
ssl_ecdh_curve X25519MLKEM768;
```

`nginx -t` で設定を検証後、NGINXをリロードしてください。従来の鍵交換グループのみを提供するクライアントはこのエンドポイントでTLSハンドシェイクを完了できません。TLSはNGINXで終端されるため、この設定はクライアントからNGINX間の接続を保護します。NGINXからEMQX間のTLSは別途設定・検証してください。

## リスナーの証明書チェーンを検査する

MQTTクライアントが受け取るチェーンをOpenSSL 3.5以降で検査します。ロードバランサーがTLSを終端する場合、クライアントはロードバランサーのチェーンを受け取ります。

1. クライアントが使用するホスト名とポートに接続します。以下の `mqtt.example.com` と `8883` を置き換えてください。プライベートCAの場合は、クライアントが信頼するCA証明書を `-CAfile root-ca.pem` で指定します。相互TLSの場合は `-cert client.pem -key client.key` も追加してください。

   ```bash
   broker_host=mqtt.example.com
   openssl s_client -connect "${broker_host}:8883" -servername "$broker_host" \
     -verify_hostname "$broker_host" -verify_return_error </dev/null
   ```

   リスナーが送信するすべての証明書のPEMコピーを含めるには `-showcerts` を追加します。

2. `Certificate chain` の下でエントリ `0`（サーバーのリーフ証明書）および中間CA証明書を確認します。`PKEY` はサブジェクトの公開鍵アルゴリズムを示し、`sigalg` は発行者がその証明書に署名するために使用したアルゴリズムを示します。以下はML-DSA-65鍵のリーフ証明書で、ECDSA発行者に依存している例です。

   ```text
   a:PKEY: ML-DSA-65, 15616 (bit); sigalg: ecdsa-with-SHA256
   ```

3. ルートCAの公開鍵を確認します。リスナーは通常ルートを省略するため、クライアントの信頼ストアからルート証明書を使用してください。オフラインで設定済みチェーンを検査するには、EMQXリスナーの `ssl_options.certfile` に指定されたPEMファイルで同じコマンドを実行します。

   ```bash
   openssl storeutl -certs -noout -text root-ca.pem |
     grep -E 'Issuer:|Subject:|Public Key Algorithm:|Signature Algorithm:'
   ```

すべてML-DSA認証経路の場合、リーフから信頼されたルートまでML-DSA公開鍵が連なり、リーフおよびすべての中間証明書にML-DSA発行者署名があることを確認してください。RSAまたはECDSA証明書のリスナーでも `X25519MLKEM768` をネゴシエート可能です。ネゴシエートされたグループは[TLSハンドシェイクの検証](#verify-the-tls-handshake)で別途確認してください。

## ML-DSA証明書でピアを認証する

ML-DSA-65サーバー証明書のみを提示するリスナーに接続するすべてのクライアントは、TLS 1.3をサポートしML-DSA-65署名を検証できる必要があります。混在環境では、既存のRSAまたはECDSAリスナーを維持し、別のリスナーにML-DSA証明書を展開してください。両者がグループをサポートすれば、既存リスナーで `X25519MLKEM768` をネゴシエート可能です。

ML-DSA-65サーバー証明書と、ML-DSA鍵および署名を通じて使用するCAチェーンを入手してください。ML-DSA-65をサポートするEMQXノードで、リスナーの `ssl_options.certfile` にPEM証明書チェーンを、`ssl_options.keyfile` に対応する秘密鍵を設定します。クライアントにはルートCA証明書を信頼させてください。[FIPS 204、ML-DSA標準](https://csrc.nist.gov/pubs/fips/204/final)もご参照ください。

EMQXリスナーで相互TLSを設定するには、各デバイスにML-DSA-65証明書を発行します。MQTT.jsの `cert` と `key` オプションにデバイス証明書と秘密鍵を設定してください。リスナー側ではクライアント証明書用のCAバンドルを `ssl_options.cacertfile` に設定し、クライアント認証を必須にします。[双方向認証でSSL/TLSを有効化する](../../develop/tls/enable.md#require-mutual-tls)をご参照ください。

## TLSハンドシェイクを検証する

OpenSSL 3.5以降を使用してリスナーが `X25519MLKEM768` をネゴシエートできるか確認します。テストにはリスナーのホスト名を `-connect`、`-servername`、`-verify_hostname` に指定し、ポートも `-connect` に含めてください。

```bash
openssl s_client -connect broker.emqx.io:8883 -servername broker.emqx.io \
  -verify_hostname broker.emqx.io -verify_return_error \
  -tls1_3 -groups X25519MLKEM768 -brief -no_ign_eof </dev/null
```

例の出力には以下の行が含まれます。

```text
Protocol version: TLSv1.3
Verification: OK
Negotiated TLS1.3 group: X25519MLKEM768
```

プライベートCAの場合は `-CAfile` にCA証明書のパスを追加してください。相互TLSの場合はクライアント証明書と秘密鍵を `-cert` と `-key` で指定します。ハイブリッド鍵交換を必須とするエンドポイントでは、`-groups X25519` でテストを繰り返し、ハンドシェイクが失敗することを確認してください。

サーバーのML-DSA-65ハンドシェイク署名を検証するには、CAファイルを指定し、コマンドに `-sigalgs mldsa65` を追加します。同じハンドシェイク内で `Signature type: mldsa65` を確認してください。相互TLSの場合はデバイス証明書でQoS 1メッセージをパブリッシュし、ブローカーがアックを返すことを確認してください。

## ポスト量子暗号への移行計画

ハイブリッド鍵交換はTLSハンドシェイクメッセージのサイズを増加させます。グループを全体のフリートで必須にする前に、代表的なデバイスやネットワークリンクでハンドシェイク成功率とレイテンシをテストしてください。証明書署名、ファームウェア署名、ハードウェアルートオブトラストをTLS鍵交換と併せて棚卸ししてください。[NIST IR 8547](https://csrc.nist.gov/pubs/ir/8547/final)もご参照ください。

米国国家安全保障システム向けには、CNSA 2.0が鍵確立にML-KEM-1024、署名にML-DSA-87を指定しています。本ガイドの `X25519MLKEM768` とML-DSA-65の例はこのプロファイル外です。アルゴリズム要件は[NSA CNSA Suiteページ](https://www.nsa.gov/Resources/CNSA-Suite/)のFAQをご参照ください。
