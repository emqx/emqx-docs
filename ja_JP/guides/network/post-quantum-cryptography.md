# MQTTでポスト量子暗号を有効化する

ポスト量子暗号（PQC）は、将来にわたって機密性を維持する必要があるMQTTデータを、今日記録された暗号化トラフィックが将来的に復号されるリスクから保護します。本ガイドでは、以下の2つの補完的な機能について説明します。

- **ハイブリッド鍵交換**：MQTTトラフィックの長期的な機密性を保護します。TLS 1.3のグループ `X25519MLKEM768` は、従来のX25519鍵共有とポスト量子アルゴリズムML-KEM-768を組み合わせてセッションシークレットを確立します。詳細は[RFC 10024](https://www.rfc-editor.org/rfc/rfc10024.html)を参照してください。
- **ポスト量子デジタル署名**：ML-DSA証明書を使用してTLSピアの認証を行います。

これらの機能は独立して導入可能です。例えば、ハイブリッド鍵交換をRSAまたはECDSA証明書と組み合わせて使用し、証明書認証を別途ML-DSAに移行することができます。

## EMQXに直接接続する

1. 公式の `emqx/emqx-enterprise:6.3.3` Dockerイメージは `X25519MLKEM768` をサポートしています。TLS経由でMQTTを受け入れる各EMQX 6.3ノードで以下のコマンドを実行してインストールを確認してください。クライアントから[TLSハンドシェイクの検証](#verify-the-tls-handshake)も可能です。

   ```bash
   emqx eval 'lists:member(x25519mlkem768, ssl:groups(default)).'
   ```

   結果が `true` であれば、そのノードはハイブリッドグループを直接ネゴシエート可能です。`false` の場合は、上記Dockerイメージを使用するか、[ハイブリッド鍵交換をサポートするロードバランサーでTLSを終端](#require-hybrid-key-exchange-at-a-load-balancer)してください。

2. TLS 1.3を受け入れるリスナーを使用します。デフォルトのポート`8883`のSSLリスナーはすでに対応しています。TLS 1.3のみに制限するには、`base.hocon`で `listeners.ssl.default.ssl_options.versions = ["tlsv1.3"]` を設定し、ノードを再起動してください。リスナーの `ciphers` 設定はTLSレコードの暗号化を制御します。

   EMQX 6.3.3のデフォルトリスナーは、クライアントがTLS 1.3の `ClientHello` で `X25519MLKEM768` と `X25519` の両方の鍵共有を送信した場合、クライアントがハイブリッドグループを先にリストしていても従来の `X25519` を選択します。クライアントが両グループを広告し、ハイブリッド鍵共有のみを送信した場合は、リスナーは `X25519MLKEM768` を選択します。

3. EMQX 6.3.3にはTLS 1.3鍵交換グループを制限するMQTTリスナー設定がありません。ハイブリッド鍵交換を必須にするには、各クライアントにTLS 1.3を必須とし `X25519MLKEM768` のみを提供させるか、[TLS終端ロードバランサーで全クライアントに対してグループを強制](#require-hybrid-key-exchange-at-a-load-balancer)してください。

## MQTT.jsでハイブリッド鍵交換を必須にする

`minVersion` を `TLSv1.3` に、`ecdhCurve` を `X25519MLKEM768` に設定してハイブリッド鍵交換を必須にします。Node.jsはブローカーの証明書とホスト名を検証します。ブローカーがこのグループをネゴシエートできない場合、TLSハンドシェイクは失敗します。

`node -p process.versions.openssl` でOpenSSL 3.5以降が報告されることを確認し、`npm install mqtt@5` でMQTT.jsをインストールしてください。

例を実行するには、`publish.mjs`として保存し、`mqtt.connectAsync`のURLをリスナーの `mqtts://` URLに置き換えてから `node publish.mjs` を実行します。スクリプトはQoS 1メッセージのブローカーからのアックを受け取るとトピックを表示します。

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

TLSパススルーの場合、クライアントはEMQXとグループをネゴシエートします。ロードバランサーでハイブリッド鍵交換を必須にするには、そこでTLSを終端してください。例えばOpenSSL 3.5以降を使用したNGINXビルドで、ポート`8883`をリッスンする `stream` サーバーに以下のディレクティブを設定し、既存の `ssl_protocols` を置き換えます。証明書やアップストリームの設定は[MQTT SSLのリバースプロキシ設定](../cluster/lb-nginx.md#configure-reverse-proxy-for-mqtt-ssl)を参照してください。

```nginx
ssl_protocols TLSv1.3;
ssl_ecdh_curve X25519MLKEM768;
```

`nginx -t` で設定を検証後、NGINXをリロードしてください。従来の鍵交換グループのみを提供するクライアントはこのエンドポイントでTLSハンドシェイクを完了できません。TLSはNGINXで終端されるため、この設定はクライアントからNGINX間の接続を保護します。NGINXからEMQX間のTLSは別途設定・検証してください。

## ML-DSA証明書でピアを認証する

ML-DSA-65サーバー証明書のみを提示するリスナーに接続するすべてのクライアントは、TLS 1.3をサポートしML-DSA-65署名を検証できる必要があります。混在環境では、既存のRSAまたはECDSAリスナーを維持し、ML-DSA証明書は別リスナーに展開してください。両側がグループをサポートしていれば、既存リスナーで `X25519MLKEM768` をネゴシエート可能です。

ML-DSA-65サーバー証明書とML-DSA鍵・署名を使用するCAチェーンを取得してください。ML-DSA-65をサポートするEMQXノードで、リスナーの `ssl_options.certfile` にPEM証明書チェーンを、`ssl_options.keyfile` に対応する秘密鍵を設定します。クライアントはルートCA証明書を信頼するよう設定してください。詳細は[FIPS 204、ML-DSA標準](https://csrc.nist.gov/pubs/fips/204/final)を参照してください。

EMQXリスナーで相互TLSを設定するには、各デバイスにML-DSA-65証明書を発行します。MQTT.jsの `cert` と `key` オプションにデバイス証明書と秘密鍵を設定してください。リスナー側はクライアント証明書用CAバンドルを `ssl_options.cacertfile` に設定し、クライアント認証を必須にします。詳細は[双方向認証付きSSL/TLSの有効化](./emqx-mqtt-tls.md#enable-ssl-tls-with-two-way-authentication)を参照してください。

## TLSハンドシェイクを検証する

OpenSSL 3.5以降を使用して、リスナーが `X25519MLKEM768` をネゴシエート可能か確認します。テストには、`-connect`、`-servername`、`-verify_hostname` にリスナーのホスト名を指定し、`-connect` にポートも含めてください。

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

プライベートCAの場合は、`-CAfile` にCA証明書のパスを追加してください。相互TLSの場合はクライアント証明書と秘密鍵を `-cert` と `-key` で指定します。ハイブリッド鍵交換を必須とするエンドポイントでは、`-groups X25519` でテストを繰り返し、ハンドシェイクが失敗することを確認してください。

サーバーのML-DSA-65ハンドシェイク署名を検証するには、CAファイルを指定し、コマンドに `-sigalgs mldsa65` を追加します。同じハンドシェイク内で `Signature type: mldsa65` を確認してください。相互TLSの場合は、デバイス証明書でQoS 1メッセージをパブリッシュし、ブローカーがアックすることを確認してください。

## ポスト量子暗号への移行計画

ハイブリッド鍵交換はTLSハンドシェイクメッセージのサイズを増加させます。グループを全体に必須化する前に、代表的なデバイスやネットワークリンクでハンドシェイク成功率とレイテンシをテストしてください。証明書署名、ファームウェア署名、ハードウェアルートオブトラストをTLS鍵交換と併せて棚卸ししてください。詳細は[NIST IR 8547](https://csrc.nist.gov/pubs/ir/8547/final)を参照してください。

米国国家安全保障システム向けには、CNSA 2.0で鍵確立にML-KEM-1024、署名にML-DSA-87が指定されています。本ガイドの `X25519MLKEM768` とML-DSA-65の例はこのプロファイル外です。アルゴリズム要件の詳細は[NSA CNSA Suiteページ](https://www.nsa.gov/Resources/CNSA-Suite/)のFAQを参照してください。
