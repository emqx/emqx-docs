---
description: "EMQXでMQTTの認可方法を選択し、MQTTX CLIまたはMQTTX Desktopで許可・拒否された操作を検証します。"
---

# MQTTのパブリッシュおよびサブスクライブ権限の制御

接続されたクライアントがどのトピックにパブリッシュまたはサブスクライブできるかを選択します。認証はクライアントの身元を確立し、認可は各要求された操作をポリシーに照らしてチェックします。

## 認可方法の選択

EMQXダッシュボードで小規模なポリシーを管理したい場合は、組み込みデータベースから始めてください。権限データが既に別のシステムに存在するか、アプリケーションロジックが必要な場合は、他の方法を選択します。

| 方法 | 利用シーン | タスク |
| --- | --- | --- |
| 組み込みデータベース | EMQXでユーザーごと、クライアントごと、共有ルールを管理したい場合。 | [EMQXでルールを作成する](built-in-database.md) |
| ACLファイル | コンパクトで順序付けられたポリシーをファイルで管理している場合。 | [ACLファイルの使用](../../guides/access-control/authz/file.md) |
| MySQL | 権限レコードがMySQLにある場合。 | [MySQLルールの照会](../../guides/access-control/authz/mysql.md) |
| PostgreSQL | 権限レコードがPostgreSQLにある場合。 | [PostgreSQLルールの照会](../../guides/access-control/authz/postgresql.md) |
| MongoDB | 権限レコードがMongoDBドキュメントの場合。 | [MongoDBルールの照会](../../guides/access-control/authz/mongodb.md) |
| Redis | Redisハッシュで許可リストを管理している場合。 | [Redis権限の読み取り](../../guides/access-control/authz/redis.md) |
| LDAP | トピック権限がLDAPディレクトリの属性として管理されている場合。 | [LDAP権限の読み取り](../../guides/access-control/authz/ldap.md) |
| HTTPサービス | アプリケーションがリクエスト時に権限判断を行う場合。 | [HTTP認可サービスの呼び出し](../../guides/access-control/authz/http.md) |

これらの方法は順序付きチェーンで組み合わせることができます。マッチした許可または拒否でチェーンは停止し、マッチしなければ次の認可者へ進みます。詳しくは[認可評価](../../guides/access-control/authz/authz.md)を参照してください。

EMQX 6.3.3以降、`authorization.ignore_backend_failures`のデフォルトは`per_security_profile`です。`legacy`プロファイルは失敗したバックエンドをスキップし、`hardened`プロファイルは操作を拒否します。明示的に`false`を設定した場合はどちらのプロファイルでも操作を拒否します。ルールレンダリング失敗やアップグレード時の挙動については[認可失敗処理](../../guides/access-control/authz/authz.md#configure-authorization-failure-handling)を参照してください。

HTTP認証器やJWTがすでにクライアントACLルールを提供している場合は[認証時に返されるACL](../../guides/access-control/authn/acl.md)を参照してください。これらのルールは設定された認可者より優先されます。スーパーユーザーは認可をバイパスします。

## 制御されたテストの準備

開発用ブローカーまたは専用のテスト環境を使用してください。認可チェーンやフォールバックポリシーの変更は、接続済みクライアントと新規接続の両方に影響します。

1. 通常の認証ユーザー`mqtt-user`を作成するか、[パスワード認証](../../get-started/password-authentication.md)のアカウントを再利用します。**Is superuser**はチェックしないでください。以下のテストでは認証時ACLをこのユーザーに付与しないでください。
2. **Access Control** -> **Authorization**を確認します。変更前に認可者、順序と有効状態、**No Match Action**、**Deny Action**、キャッシュ設定を記録し、必要に応じて復元できるようにします。
3. **Settings**を開き、**No Match Action**を明示的に`deny`に設定します。テスト用に**Deny Action**は`ignore`を使用し、拒否された操作で接続が切断されないようにします。
4. 同じ**Settings**パネルで**Enable Client Cache**をオフにして保存します。既存のキャッシュされた決定は**Clear Client Cache**でクリアしてください。外部バックエンドを使用している場合は、その外部リソースキャッシュも無効にするか、ポリシー変更ごとに両方のキャッシュをクリアしてください。[キャッシュ制御](../../guides/access-control/authz/authz.md#client-authorization-cache)を参照してください。
5. このテスト環境で無関係な認可者は無効にしてください。特に、最終的に許可ルールを持つ有効なファイル認可者は、新しい認可者がマッチしないリクエストを許可してしまう可能性があります。

`no_match = deny`は、どの認可者もマッチするルールを返さなかった場合にのみ操作を拒否します。デフォルトのファイルポリシーは`legacy`セキュリティプロファイル下でマッチしない操作を許可します。既存のファイルは`{allow, all}.`で終わっている場合もあります。実際のポリシーを確認してください。フォールバックのみの変更では許可ルールを上書きしません。

## 認可ルールの検証

これらの検証を行う前に、[組み込みデータベース認可者を作成](built-in-database.md#create-the-authorizer-in-the-dashboard)し、[例のユーザー名ルールを追加](built-in-database.md#add-a-username-rule)してください。その後ここに戻りポリシーを検証します。

テストポリシーは`mqtt-user`に`docs/authz/allowed/#`へのパブリッシュとサブスクライブを許可し、それ以外のトピックは隔離されたテスト環境で拒否します。MQTT 5クライアントを使用し、認可理由コードを確認してください。

以下のいずれかの方法を選択してください。ローカル学習用にはMQTTX CLI、GUIクライアントを好む場合はMQTTX Desktopを使用します。どちらも許可されたメッセージ配信と拒否されたサブスクライブおよびパブリッシュを検証します。CLIは拒否操作時に新規接続を使用します。Desktopの手順は**Deny Action**が`ignore`の場合、拒否後も同じ接続が使用可能であることを検証します。

接続成功は認証成功を示すのみで、トピックアクセスを証明しません。許可されたペイロードの正確さと拒否された操作に対する明示的なエラーを確認してください。受信メッセージがないだけでは拒否を証明しません。

### MQTTX CLIでの検証

これらのコマンドはQuick StartのMQTTX CLI、MQTT 5、使い捨てのQuick Startエンドポイントとアカウントを使用します。MQTTホストポートを変更した場合はすべてのコマンドの`1883`を置き換えてください。別のブローカーを使う場合はそのエンドポイント、認証情報、TLS設定を使用してください。

1. ターミナル1でサブスクライブし、`Subscribed`を待ちます。

   ```bash
   mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i docs-authz-sub \
     -u mqtt-user -P 'Example-only-password!' --reconnect-period 0 \
     -t 'docs/authz/allowed/#' -q 1
   ```

2. ターミナル2でパブリッシュし、ターミナル1で正確なペイロードを確認します。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i docs-authz-pub \
     -u mqtt-user -P 'Example-only-password!' --reconnect-period 0 \
     -t docs/authz/allowed/check -q 1 -m '{"test_id":"authz-allowed-001"}'
   ```

3. ターミナル1を起動したまま、ターミナル2で拒否されるサブスクライブを試します。

   ```bash
   mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i docs-authz-denied-sub \
     -u mqtt-user -P 'Example-only-password!' --reconnect-period 0 \
     -t 'docs/authz/denied/#' -q 1
   mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i docs-authz-broad-sub \
     -u mqtt-user -P 'Example-only-password!' --reconnect-period 0 \
     -t '#' -q 1
   ```

   MQTTX CLI 1.13.0では`Subscription negated`とコード`135`（16進数`0x87`の10進数）が報告されるはずです。

4. 拒否されるパブリッシュをテストします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i docs-authz-denied-pub \
     -u mqtt-user -P 'Example-only-password!' --reconnect-period 0 \
     -t docs/authz/denied/check -q 1 -m '{"test_id":"authz-denied-001"}'
   ```

   `Publish error: Not authorized`が表示されることを期待してください。受信メッセージがないだけではブローカーがパブリッシュを拒否した証明にはなりません。

5. 許可されたパブリッシュを`authz-allowed-002`で繰り返し、ターミナル1で新しいペイロードが届くことを確認します。終了時はCtrl+Cでサブスクライバーを停止してください。

これらのCLI拒否チェックは新規接続を使用します。同じ接続が拒否後も生存する様子を観察するには[MQTTX Desktop](#verify-with-mqttx-desktop)を使用してください。

### MQTTX Desktopでの検証

MQTTXで、ユーザー名`mqtt-user`、既存のパスワード、異なるクライアントID `docs-authz-sub` と `docs-authz-pub`でブローカーへの2つの接続を作成します。リスナーに必要なTLS設定を使用してください。MQTTX Desktop 1.13.0では**Auto Reconnect**をオフにして、接続が生存しているか再接続かを区別できるようにします。

1. 両方のクライアントを接続します。
2. `docs-authz-sub`で`docs/authz/allowed/#`をQoS 1でサブスクライブし、成功を確認します。
3. `docs-authz-pub`で作成エリアのトピックとペイロードを`docs/authz/allowed/check`と`{"test_id":"authz-allowed-001"}`に置き換えます。Retainオフ、QoS 1でパブリッシュし、サブスクライバーの**Received**タブで正確なペイロードを確認します。
4. `docs/authz/denied/#`および`#`へのサブスクライブを試みます。いずれもMQTT 5の理由コード`0x87`（Not authorized）で失敗するはずです。Desktopは**Failed to Subscribe**と**Not authorized (Code: 135)**を報告します。`135`は`0x87`の10進数です。サブスクライブダイアログは失敗時に開いたままなので、次の操作前に**Cancel**を選択してください。
5. `docs/authz/denied/check`に`{"test_id":"authz-denied-001"}`をQoS 1でパブリッシュします。Desktopは**Error: Publish error: Not authorized**を報告し、PUBACK `0x87`に対応します。**Published**の下にメッセージバブルを追加することはできますが、その記録だけではブローカーがパブリッシュを受け入れた証明にはなりません。
6. どちらのクライアントも切断せずに、`docs/authz/allowed/check`に`{"test_id":"authz-allowed-002"}`をパブリッシュします。**Received**に新しいペイロードが届くことを確認してください。**Deny Action**が`ignore`の場合、両方の接続は拒否された操作後も生存しているはずです。

### ブローカー側の結果確認

ブローカー側の確認には認可者の**Overview**やクライアントトレースを参照してください。このポリシーは許可ルールを持ち、他のトピックは**No Match Action** `deny`に依存しています。拒否されたリクエストは認可者の**No match**カウントを増やし、**Deny**カウントはゼロのままの場合があります。認可者のメトリクスはその認可者の結果を示し、チェーンの最終決定ではありません。最終拒否はクライアントのエラーやトレースで確認してください。

## オプション：別ユーザーの権限検証

`mqtt-user`に付与された権限が、認可ルールにマッチしない別の認証済みユーザーにも同じトピックアクセスを許可しないことを検証します。

異なる使い捨てパスワードで通常のMQTTユーザー`docs-other`を作成し、**Is superuser**はチェックしないでください。既に存在する場合は既存アカウントを変更せず、新しいテスト用ユーザー名を選択してください。このユーザーにはトピックルールや認証時ACLを付与しないでください。クライアントID `docs-authz-other`で接続し、接続は成功するはずですが、`docs/authz/allowed/#`のサブスクライブと`docs/authz/allowed/check`へのQoS 1パブリッシュは拒否されるべきです。CONNECT失敗は認証結果であり、認可の動作を証明しません。この検証後はテスト用に作成した認証アカウントのみ削除し、`mqtt-user`とそのパスワードは次の演習のために保持してください。

MQTT 3.1.1、QoS 0、または**Deny Action**が`disconnect`の場合は挙動が異なります。[拒否操作の挙動](../../guides/access-control/authz/authz.md)を参照してください。

## 次のステップ

テストクライアントを切断してください。設定を一時的なテスト用に変更した場合は、記録した認可者、順序と有効状態、**No Match Action**、**Deny Action**、キャッシュ設定を復元してください。影響を受けるキャッシュされた決定をクリアしてから再接続し、意図したポリシーを検証してください。必要なルールやアカウントは保持し、不要になったテストデータのみ削除してください。

- [認可者の順序管理とメトリクス確認](../../guides/access-control/authz/authz.md#manage-authorizers)
- [ポリシー変更とキャッシュ結果の管理](../../guides/access-control/authz/authz.md#client-authorization-cache)
- [トピックフィルター、プレースホルダー、失敗時の挙動の確認](../../guides/access-control/authz/authz.md)
- [セキュリティプロファイルの選択](../../guides/access-control/security-profile.md)
