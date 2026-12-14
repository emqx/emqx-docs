# MQTT 5.0 強化認証 - SCRAM

この認証機構は、[Salted Challenge Response Authentication Mechanism (SCRAM)](https://en.wikipedia.org/wiki/Salted_Challenge_Response_Authentication_Mechanism) 認証を実装しており、EMQX の組み込みデータベースを使用してクライアント資格情報（_ユーザー_）を管理します。

SCRAM はパスワード検証よりも複雑な仕組みであり、接続時に追加の MQTT パケットのやり取りが必要です。SCRAM 認証は外部データソースに依存せず、シンプルかつ軽量に利用できます。

::: tip
SCRAM 認証機構は MQTT 5.0 接続のみをサポートしています。
:::

::: warning CONNECT の Username 要件
EMQX 6.2.4 以降、クライアントは MQTT の `CONNECT` パケットで空でない `Username` を送信し、SCRAM のやり取りでデコードされたユーザー名と完全に一致させる必要があります。アップグレード前にクライアントの設定をこの要件に合わせてください。再認証時も、認証された ID は元の `CONNECT` パケットの `Username` と一致している必要があります。

`Username` が欠落、空、または認証済み ID と異なる場合、EMQX は初回接続時に `CONNACK` パケットで `Not authorized` (`0x87`) を返し、再認証時には `DISCONNECT` パケットを返します。失敗の原因を調査するには、`authentication_failure` ログで `enhanced_auth_username_mismatch` と認証方式を確認してください。
:::

## ダッシュボードでの設定

1. [EMQX ダッシュボード](http://127.0.0.1:18083/#/authentication) にアクセスし、左側ナビゲーションメニューの **アクセス制御** -> **認証** をクリックします。
2. 右上の **作成** をクリックし、**Mechanism** に **SCRAM**、**Backend** に **Built-in Database** を選択します。すると **設定** タブに移動します。
3. 認証バックエンドの設定を以下のように行います：
   - **Password Hash**：パスワードハッシュアルゴリズムを選択します。`sha256` または `sha512`。
   - **Iteration Count**：SCRAM 認証プロセスでパスワードをハッシュ化する際の反復回数を定義します。反復回数が多いほど計算コストが増え、ブルートフォース攻撃に対する耐性が高まります。デフォルトは `4096` です。この値はパフォーマンスとセキュリティに影響するため、システム要件に応じて調整してください。
   - **Precondition**：[Variform 式](../../configuration/configuration.md#variform-expressions)で、クライアント接続に対してこの組み込みデータベース認証機構を適用するかどうかを制御します。式はクライアントの属性（`username`、`clientid`、`listener` など）に対して評価され、結果が文字列 `"true"` の場合のみ認証機構が呼び出されます。詳細は [認証の前提条件](./authn.md#authentication-preconditions) を参照してください。
4. **作成** をクリックして設定を完了します。

## 設定ファイルでの設定例

```hcl
{
    mechanism = scram
    backend = built_in_database
    algorithm = sha512
    iteration_count = 4096
}
```

項目の説明：

- `algorithm`：パスワードハッシュアルゴリズム。選択肢は `sha256` または `sha512`。
- `iteration_count`（省略可能）：SCRAM の反復回数パラメータ。デフォルトは `4096`。

## 認証フロー

以下の図は、SCRAM-SHA-256 認証が成功した際の MQTT パケット交換を示しています。

```mermaid
sequenceDiagram
    participant C as Client
    participant S as EMQX
    C->>S: CONNECT (Username=SCRAM username, Authentication Method=SCRAM-SHA-256, Authentication Data=client-first-data)
    S-->>C: AUTH (rc=0x18, Authentication Method=SCRAM-SHA-256, Authentication Data=server-first-data)
    C->>S: AUTH (rc=0x18, Authentication Method=SCRAM-SHA-256, Authentication Data=client-final-data)
    S-->>C: CONNACK (rc=0, Authentication Method=SCRAM-SHA-256, Authentication Data=server-final-data)
```
