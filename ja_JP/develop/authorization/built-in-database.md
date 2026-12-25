---
description: "EMQX の組み込みデータベースに認可ルールを設定し、権限を管理して、MQTT 操作の許可と拒否を検証します。"
---

# 組み込みデータベースで MQTT 操作を認可する

EMQX に権限ルールを保存し、EMQX ダッシュボードまたは管理 API で管理します。この例では、認証済みのユーザー `mqtt-user` に `docs/authz/allowed/#` の範囲内でパブリッシュとサブスクライブする権限を付与します。

<a id="prerequisites"></a>

## 前提条件

[隔離されたテスト環境の準備](index.md#prepare-a-controlled-test)を完了します。通常の認証済みユーザーを使用し、競合するテスト用認可器を除外し、`no_match = deny` を設定して、ポリシーの検証中はキャッシュを無効にしてください。認可データベースはルールを保存するものであり、MQTT パスワードの作成や接続の認証は行いません。

<a id="create-the-authorizer-in-the-dashboard"></a>

## ダッシュボードで認可器を作成する

1. **Access Control** -> **Authorization** を開きます。
2. **Create** -> **Built-in Database** -> **Next** を選択します。すでに認可器が存在する場合は、それを編集してください。
3. この例では **Max Rules** を `100` のままにします。これはクライアントまたはユーザーごとの最大ルール数です。
4. **Precondition** を空欄のままにし、認可器が有効であることを確認して、設定を保存します。
5. 認可器の **Actions** 列から **Permissions** を開きます。

設定の詳細は[認可器のオプション](#authorizer-options)を参照してください。

<a id="authorizer-options"></a>

## 認可器のオプション

- **Max Rules**（`max_rules`）: クライアントまたはユーザーごとの最大ルール数。デフォルトは `100` です。ルールが多い場合はパフォーマンスに影響する可能性があるため、上限を増やす前に想定される負荷でポリシーをテストしてください。
- **Precondition**（`precondition`）: EMQX が認可器を呼び出す条件を選択するオプションの Variform 式。省略するか空欄にすることで、事前条件を適用しません。式が `true` に評価されない場合、EMQX は認可器をスキップします。[認可器の事前条件](../../guides/access-control/authz/authz.md#authorizer-preconditions)を参照してください。

<a id="create-the-authorizer-with-a-configuration-file"></a>

## 設定ファイルで認可器を作成する

ダッシュボードで認可器を作成する代わりに、この方法を使用できます。以下の認可器オブジェクトは `authorization.sources` に含めます。追加するだけではルールデータベースにルールは登録されません。

```hocon
{
  type = built_in_database
  enable = true
  max_rules = 100
}
```

権限レコードはダッシュボードまたは API で別途管理してください。[設定の管理元と認可器の順序](../../guides/access-control/authz/authz.md#manage-authorizers)を参照してください。

<a id="configure-authorization-rules"></a>

## 認可ルールを設定する

ダッシュボードでルールの適用範囲を選択し、権限を設定します。API を使用する手順については[管理 API を使用する](#use-the-management-api)を参照してください。

<a id="choose-the-rule-scope"></a>

### ルールの適用範囲を選択する

| 適用範囲 | セレクター | 用途 |
| --- | --- | --- |
| Client ID | 正確なクライアント ID | 特定のクライアント ID を使用する接続の権限。 |
| Username | 正確なユーザー名 | 特定のユーザー名を使用する接続の権限。 |
| All Users | 正確な ID の指定は不要 | 共通ルール。必要に応じて ID パターン、IP アドレス範囲、リスナー、ゾーンで制約できます。 |

ルールリスト内では順序が重要です。最初にマッチしたルールによって判定されます。適用範囲が重複するポリシーは慎重に設定し、マッチするすべての適用範囲が組み合わされると想定せずに、有効な結果をテストしてください。

<a id="common-rule-fields"></a>

### 共通のルールフィールド

以下のダッシュボードのフィールドは、すべての適用範囲で利用できます。

| フィールド | 説明とオプション |
| --- | --- |
| **Action** | マッチさせる操作: **Publish**、**Subscribe**、または **Publish & Subscribe**。 |
| **Permission** | マッチした操作の判定: **Allow** または **Deny**。 |
| **Topic** | マッチさせるトピックまたはトピックフィルター。`+`、`#`、[トピックプレースホルダー](../../guides/access-control/authz/authz.md#topic-placeholders)をサポートします。サブスクリプションとリテラルの `eq` マッチングの意味については[トピックマッチング](../../guides/access-control/authz/authz.md)を参照してください。 |
| **QoS** | マッチさせる QoS レベル。`0`、`1`、`2` から 1 つ以上を選択します。 |
| **Retain** | マッチさせるパブリッシュの Retain フラグ: `true`、`false`、または **All**。この制限はパブリッシュにのみ適用されます。 |
| **IP Address Range** | 正確なクライアント IP アドレスまたは `192.168.1.0/24` などの CIDR 範囲。 |
| **Listener** | `tcp:default` や `ws:default` など、`{type}:{name}` 形式のリスナー。 |
| **Zone** | ルールが適用されるゾーン。 |

<a id="scope-specific-fields"></a>

### 適用範囲固有のフィールド

| 適用範囲 | 必須フィールド | オプションの ID フィルター |
| --- | --- | --- |
| **Client ID** | **Client ID**: 正確なクライアント ID。 | **Username Pattern**: ユーザー名にマッチする正規表現。 |
| **Username** | **Username**: 正確なユーザー名。 | **Client ID Pattern**: クライアント ID にマッチする正規表現。 |
| **All Users** | 正確なクライアント ID またはユーザー名の指定は不要。 | **Client ID Pattern** と **Username Pattern**。 |

たとえば、`^device-user-.*` は `device-user-` で始まるユーザー名にマッチし、`^sensor-.*` は `sensor-` で始まるクライアント ID にマッチします。これらのパターンは正規表現であり、MQTT トピックフィルターとは異なります。

<a id="add-a-username-rule"></a>

### ユーザー名ルールを追加する

1. 認可器の **Permissions** ページで **Username** を選択し、**Add** を選択します。
2. ユーザー名 `mqtt-user` を入力します。このグローバルテストアカウントでは **Namespace** をオフのままにします。
3. 以下の値で権限を追加します。

   | フィールド | 値 |
   | --- | --- |
   | Action | Publish & Subscribe |
   | Permission | Allow |
   | Topic | `docs/authz/allowed/#` |
   | QoS | `0`、`1`、`2` |
   | Retain | All |
4. **Add** を選択してルールを保存します。このテストではすべてを許可するルールを追加しないでください。

このトピックのサブツリー内の両方の操作が許可されます。その範囲外のリクエストは、このポリシーのルールにマッチせず、明示的に設定した最終フォールバックによって拒否されます。

![ユーザー名の認可ルールの設定](assets/built-in-database-username-rule.jpg)

<a id="order-permissions"></a>

### 権限の順序を設定する

ルールセットの追加・編集時に **Add Permission** をクリックして権限を追加します。**Up** と **Down** で評価順序を調整し、ルールセットを保存します。

**All Users** ルールの場合は、ルール行の **Actions** 列の **More** メニューを使用して **Move Up**、**Move Down**、**Move to Top**、または **Move to Bottom** を選択します。ルールは上から下に評価され、最初にマッチしたルールによって判定されます。この操作は組み込みデータベース内のルールの順序を変更するもので、認可チェーン内の認可器の順序は変更しません。

<a id="edit-or-delete-rules"></a>

### ルールを編集または削除する

1. **Permissions** ページで、適用範囲のタブからルールを探します。
2. **Actions** の **Edit** をクリックして権限、マッチングパターン、IP アドレス範囲を変更し、保存します。不要になったルールを削除するには **Delete** をクリックします。
3. 必要に応じて影響を受ける認可キャッシュをクリアし、[許可される操作と拒否される操作の両方を検証](index.md#verify-authorization-rules)します。[ルール変更が反映されるタイミング](../../guides/access-control/authz/authz.md#when-authorization-rule-changes-take-effect)を参照してください。

<a id="use-the-management-api"></a>

## 管理 API を使用する

ダッシュボードのルール管理の代わりに API を使用できます。認可器がすでに存在する場合は作成リクエストをスキップし、以下のエンドポイントでルールを管理します。ルールを適用したら、[ポリシーを検証する](#verify-the-policy)に進んでください。

管理リクエストの認証には、権限を付与した API キーまたはサポートされている Bearer トークンフローを使用します。[管理 API 認証](../../guides/api.md)を参照してください。MQTT ユーザーの認証情報と管理 API の認証情報は異なります。

認可器を作成するには、以下の JSON ボディを `POST /api/v5/authorization/sources` に送信します。

```json
{
  "type": "built_in_database",
  "enable": true,
  "max_rules": 100
}
```

サンプルのユーザー名ルールを作成するには、以下の JSON ボディを `POST /api/v5/authorization/sources/built_in_database/rules/users` に送信します。

```json
[
  {
    "username": "mqtt-user",
    "rules": [
      {
        "permission": "allow",
        "action": "all",
        "topic": "docs/authz/allowed/#",
        "qos": [0, 1, 2],
        "retain": "all"
      }
    ]
  }
]
```

エンドポイントによってボディの形式が異なります。

| 操作 | `/api/v5` に続くメソッドとパス | ボディ |
| --- | --- | --- |
| ユーザー名ルールを作成する | `POST /authorization/sources/built_in_database/rules/users` | `username` と `rules` を含むオブジェクトの配列。 |
| 1 ユーザーのルールを置き換える | `PUT /authorization/sources/built_in_database/rules/users/{username}` | `username` と置き換え用の完全な `rules` を含む単一オブジェクト。 |
| クライアント ID ルールを作成する | `POST /authorization/sources/built_in_database/rules/clients` | `clientid` と `rules` を含むオブジェクトの配列。 |
| 1 クライアントのルールを置き換える | `PUT /authorization/sources/built_in_database/rules/clients/{clientid}` | `clientid` と置き換え用の完全な `rules` を含む単一オブジェクト。 |
| All Users ルールを作成または置き換える | `POST /authorization/sources/built_in_database/rules/all` | `rules` を含む単一オブジェクト。ルールセットの配列ではありません。 |

上記の PUT 操作は指定したユーザーまたはクライアントのルールリスト全体を置き換えます。All Users の POST 操作も All Users ルールリスト全体を置き換えます。置き換え時に省略されたルールは削除されるため、置き換え前に既存のルールを保存してください。

たとえば、以下のボディは All Users のルールリストを 1 つの拒否ルールに置き換えます。この別例はユーザー名の手順には必要ありません。All Users ルールをすべて置き換える意図がない限り、既存のポリシーに適用しないでください。

```json
{
  "rules": [
    {"permission": "deny", "action": "all", "topic": "private/#"}
  ]
}
```

ルールには `permission`、`action`、`topic` が必要です。オプションのフィールドには `qos`（整数の配列）、`retain`（`true`、`false`、または `"all"`）、`username_re`、`clientid_re`、`ipaddr`、`listener`、`listener_re`、`zone`、`zone_re` が含まれます。`qos` を省略するとルールはすべての QoS レベルに適用されます。[フィルターとプレースホルダーの意味](../../guides/access-control/authz/authz.md)を参照してください。

<a id="verify-the-policy"></a>

## ポリシーを検証する

[許可される操作と拒否される操作のテスト](index.md#verify-authorization-rules)を実行します。ペイロード `authz-allowed-001` が到達すること、より広いサブスクリプション `#` が拒否されること、および拒否されるパブリッシュでブローカー側の拒否または MQTT 5 の否定応答が発生することを確認します。

拒否されるはずの操作が成功する場合は、その他のルールの適用範囲と認可器、スーパーユーザーの状態、認証 ACL、キャッシュを確認してください。認可器の `Connected` ステータスだけでは、そのルールがこの操作を処理したことを確認できません。

<a id="clean-up"></a>

## クリーンアップ

完了したらテストクライアントを切断します。一時的なテストのために設定を変更した場合は、記録した認可チェーン、**No Match Action**、**Deny Action**、キャッシュ設定を復元します。変更した既存のルールを以前の内容に戻し、影響を受けるキャッシュ済みの判定をクリアして、意図したポリシーを検証してください。

この演習用に作成した不要なテストルールとアカウントのみを削除してください。学習を続けるために必要なアカウントを含め、まだ使用中のルールとアカウントは保持します。
