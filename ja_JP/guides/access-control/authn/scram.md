# MQTT 5.0 強化認証 - SCRAM

この認証機構は、[Salted Challenge Response Authentication Mechanism (SCRAM)](https://en.wikipedia.org/wiki/Salted_Challenge_Response_Authentication_Mechanism) 認証を実装しており、EMQXの組み込みデータベースにクライアント資格情報（ユーザー）を保存します。

SCRAMはパスワード検証よりも複雑な仕組みで、接続時に追加のMQTTパケットのやり取りが必要です。SCRAM認証は外部データソースに依存せず、シンプルかつ軽量に利用できます。

::: tip
SCRAM認証機構はMQTT 5.0接続のみをサポートしています。
:::

::: warning CONNECTのUsername要件
EMQX 6.3.4以降、SCRAM交換からデコードされた認証済みのユーザー名は、空でないMQTTセッションのユーザー名と一致する必要があります。これは再認証時も同様です。デフォルトでは、`CONNECT`パケットに一致するユーザー名を送信してください。`peer_cert_as_username`がセッションユーザー名を提供する場合は、証明書由来のユーザー名を認証に使用します。その場合、`CONNECT`のユーザー名は任意で異なっていても構いません。

`Username`が欠落、空、または認証済みIDと異なる場合、EMQXは初回接続時に`CONNACK`パケットで`Not authorized`（`0x87`）を返し、再認証時には`DISCONNECT`パケットを返します。失敗の診断には、`authentication_failure`ログの`enhanced_auth_username_mismatch`および認証方式を確認してください。
:::

## ダッシュボードでの設定

1. [EMQXダッシュボード](http://127.0.0.1:18083/#/authentication)の左ナビゲーションメニューで、**アクセス制御** -> **認証**をクリックします。
2. 右上の**作成**をクリックし、**Mechanism**に**SCRAM**、**Backend**に**Built-in Database**を選択します。すると**設定**タブに移動します。
3. 認証バックエンドの以下の設定を行います：
   - **Password Hash**：パスワードハッシュアルゴリズムを選択します。`sha256`または`sha512`。
   - **Iteration Count**：SCRAM認証プロセスでパスワードをハッシュ化する際の反復回数を指定します。反復回数が多いほどハッシュ計算に時間がかかり、ブルートフォース攻撃に対する耐性が高まります。デフォルトは`4096`です。パフォーマンスとセキュリティのバランスを考慮して調整してください。
   - **Precondition**：[Variform式](../../configuration/configuration.md#variform-expressions)で、クライアント接続に対してこの組み込みデータベース認証機構を適用するかどうかを制御します。式はクライアントの属性（`username`、`clientid`、`listener`など）に対して評価され、結果が文字列の`"true"`の場合のみ認証機構が呼び出されます。詳細は[認証の前提条件](./authn.md#authentication-preconditions)を参照してください。
4. **作成**をクリックして設定を完了します。

## 設定項目での設定例

```hcl
{
    mechanism = scram
    backend = built_in_database
    algorithm = sha512
    iteration_count = 4096
}
```

項目の説明：

- `algorithm`：パスワードハッシュアルゴリズム。選択肢は`sha256`または`sha512`
- `iteration_count`（任意）：SCRAMの反復回数パラメータ。デフォルトは`4096`

## 認証フロー

以下の図は、SCRAM-SHA-256認証が成功した際のMQTTパケット交換を示しています。

```mermaid
sequenceDiagram
    participant C as Client
    participant S as EMQX
    C->>S: CONNECT (Username=SCRAM username, Authentication Method=SCRAM-SHA-256, Authentication Data=client-first-data)
    S-->>C: AUTH (rc=0x18, Authentication Method=SCRAM-SHA-256, Authentication Data=server-first-data)
    C->>S: AUTH (rc=0x18, Authentication Method=SCRAM-SHA-256, Authentication Data=client-final-data)
    S-->>C: CONNACK (rc=0, Authentication Method=SCRAM-SHA-256, Authentication Data=server-final-data)
```
