# MQTT 5.0 強化認証 - SCRAM

この認証機構は、[Salted Challenge Response Authentication Mechanism (SCRAM)](https://en.wikipedia.org/wiki/Salted_Challenge_Response_Authentication_Mechanism) 認証を実装しており、EMQXの組み込みデータベースにクライアント資格情報（ユーザー）を格納して使用します。

SCRAMはパスワード検証よりも複雑な仕組みで、接続時に追加のMQTTパケットのやり取りが必要です。SCRAM認証は外部データソースに依存せず、シンプルかつ軽量に利用できます。

::: tip
SCRAM認証機構はMQTT 5.0接続のみをサポートしています。
:::

::: warning CONNECTのUsername要件
SCRAM交換から復号された認証済みのユーザー名は、空でないMQTTセッションのユーザー名と一致している必要があります。再認証時も同様です。デフォルトでは、`CONNECT`パケットに一致するユーザー名を送信します。`peer_cert_as_username`がセッションユーザー名を提供する場合は、証明書由来のユーザー名を認証に使用します。その場合、`CONNECT`のユーザー名は任意であり、異なっていてもかまいません。

`Username`が存在しない、空、または認証済みのIDと異なる場合、EMQXは初回接続時に`CONNACK`パケットで`Not authorized`（`0x87`）を返し、再認証時には`DISCONNECT`パケットを返します。失敗の原因を調査するには、`authentication_failure`ログの`enhanced_auth_username_mismatch`および認証方式を確認してください。
:::

## ダッシュボードでの設定

1. [EMQXダッシュボード](http://127.0.0.1:18083/#/authentication)で、左側のナビゲーションメニューから **アクセス制御** -> **認証** をクリックします。
2. 右上の **作成** をクリックし、**Mechanism** に **SCRAM**、**Backend** に **Built-in Database** を選択します。すると **設定** タブに移動します。
3. 認証バックエンドの以下の設定を行います：
   - **Password Hash**：パスワードハッシュアルゴリズムを選択します。`sha256` または `sha512`。
   - **Iteration Count**：SCRAM認証プロセスでパスワードをハッシュ化する際の反復回数を定義します。反復回数が多いほど計算コストが増え、ブルートフォース攻撃に対する耐性が高まります。デフォルトは `4096` です。この値を調整するとパフォーマンスとセキュリティに影響するため、システム要件に応じて設定してください。
   - **Precondition**：[Variform式](../../configuration/configuration.md#variform-expressions)で、クライアント接続に対してこの組み込みデータベース認証機構を適用するかどうかを制御します。式はクライアントの属性（`username`、`clientid`、`listener`など）に対して評価され、結果が文字列の `"true"` の場合にのみ認証機構が呼び出されます。それ以外の場合はスキップされます。詳細は[認証機構の前提条件](./authn.md#authenticator-preconditions)を参照してください。
4. **作成** をクリックして設定を完了します。

## 設定項目による設定

設定例：

```hcl
{
    mechanism = scram
    backend = built_in_database
    algorithm = sha512
    iteration_count = 4096
}
```

項目の説明：

- `algorithm`：パスワードハッシュアルゴリズム。選択肢は `sha256` と `sha512`
- `iteration_count`（任意）：SCRAMの反復回数パラメータ。デフォルトは `4096`

## 認証フロー

以下の図は、SCRAM-SHA-256認証が成功した際のMQTTパケットのやり取りを示しています。

```mermaid
sequenceDiagram
    participant C as Client
    participant S as EMQX
    C->>S: CONNECT (Username=SCRAM username, Authentication Method=SCRAM-SHA-256, Authentication Data=client-first-data)
    S-->>C: AUTH (rc=0x18, Authentication Method=SCRAM-SHA-256, Authentication Data=server-first-data)
    C->>S: AUTH (rc=0x18, Authentication Method=SCRAM-SHA-256, Authentication Data=client-final-data)
    S-->>C: CONNACK (rc=0, Authentication Method=SCRAM-SHA-256, Authentication Data=server-final-data)
```
