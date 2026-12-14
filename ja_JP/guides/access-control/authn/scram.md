# MQTT 5.0 強化認証 - SCRAM

この認証方式は、[Salted Challenge Response Authentication Mechanism (SCRAM)](https://en.wikipedia.org/wiki/Salted_Challenge_Response_Authentication_Mechanism) を実装しており、EMQXの組み込みデータベースにクライアント認証情報（ユーザー）を保存します。

SCRAMはパスワード認証よりも複雑な仕組みで、接続時に追加のMQTTパケット交換が必要です。SCRAM認証は外部データソースに依存せず、シンプルかつ軽量に利用できます。

::: tip
SCRAM認証方式はMQTT 5.0接続のみをサポートしています。
:::

::: warning CONNECTのUsername要件
EMQX 6.2.4以降、クライアントはMQTTの`CONNECT`パケットで空でない`Username`を送信し、SCRAM交換でデコードされたユーザー名と完全に一致させる必要があります。アップグレード前にクライアントの設定をこの要件に合わせてください。再認証時も、認証されたIDは元の`CONNECT`パケットの`Username`と一致している必要があります。

`Username`が欠落、空、または認証IDと異なる場合、EMQXは初回接続時に`CONNACK`パケットで`Not authorized`（`0x87`）を返し、再認証時には`DISCONNECT`パケットを返します。障害の診断には、`authentication_failure`ログの`enhanced_auth_username_mismatch`および認証方式を確認してください。
:::

## ダッシュボードでの設定

1. [EMQXダッシュボード](http://127.0.0.1:18083/#/authentication)の左側ナビゲーションメニューから **アクセス制御** -> **認証** をクリックします。
2. 右上の **作成** をクリックし、**Mechanism** に **SCRAM**、**Backend** に **Built-in Database** を選択します。これで **設定** タブに移動します。
3. 認証バックエンドの設定を以下のように行います：
   - **Password Hash**：パスワードハッシュアルゴリズムを選択します。`sha256` または `sha512`。
   - **Iteration Count**：SCRAM認証プロセスでパスワードをハッシュ化する際の反復回数を定義します。反復回数が多いほど計算コストが増え、ブルートフォース攻撃に対する耐性が高まります。デフォルトは `4096` です。この値はパフォーマンスとセキュリティに影響するため、システムの要件に応じて調整してください。
   - **Precondition**：[Variform式](../../configuration/configuration.md#variform-expressions)で、クライアント接続に対してこの組み込みデータベース認証を適用するかどうかを制御します。式はクライアントの属性（`username`、`clientid`、`listener`など）に基づいて評価され、結果が文字列 `"true"` の場合のみ認証が実行されます。それ以外の場合はスキップされます。詳細は[認証の前提条件](./authn.md#authentication-preconditions)をご参照ください。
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

- `algorithm`：パスワードハッシュアルゴリズム。選択肢は `sha256` と `sha512`
- `iteration_count`（任意）：SCRAMの反復回数。デフォルトは `4096`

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
