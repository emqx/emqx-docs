---
description: "EMQX の MQTT 認可方式を選択し、MQTTX CLI または MQTTX Desktop で操作の許可と拒否を検証します。"
---

# MQTT のパブリッシュとサブスクライブの権限を制御する

接続済みのクライアントがパブリッシュまたはサブスクライブできるトピックを選択します。認証はクライアントの身元を確認し、認可は要求された各操作をポリシーに照らしてチェックします。

<a id="choose-an-authorization-method"></a>

## 認可方式を選択する

EMQX ダッシュボードで小規模なポリシーを管理する場合は、組み込みデータベースから始めてください。権限データがすでに別のシステムに保存されている場合や、アプリケーションのロジックが必要な場合は、対応する方式を選択します。

| 方式 | 用途 | タスク |
| --- | --- | --- |
| 組み込みデータベース | EMQX でユーザーごと、クライアントごと、および共通のルールを管理する。 | [EMQX でルールを作成する](built-in-database.md) |
| ACL ファイル | コンパクトな順序付きポリシーをファイルとして管理する。 | [ACL ファイルを使用する](../../guides/access-control/authz/file.md) |
| MySQL | 権限レコードが MySQL に保存されている。 | [MySQL のルールをクエリする](../../guides/access-control/authz/mysql.md) |
| PostgreSQL | 権限レコードが PostgreSQL に保存されている。 | [PostgreSQL のルールをクエリする](../../guides/access-control/authz/postgresql.md) |
| MongoDB | 権限レコードが MongoDB ドキュメントである。 | [MongoDB のルールをクエリする](../../guides/access-control/authz/mongodb.md) |
| Redis | Redis のハッシュで許可リストを管理する。 | [Redis の権限を読み取る](../../guides/access-control/authz/redis.md) |
| LDAP | トピック権限が LDAP ディレクトリ内の属性である。 | [LDAP の権限を読み取る](../../guides/access-control/authz/ldap.md) |
| HTTP サービス | リクエスト時にアプリケーションが権限を判断する。 | [HTTP 認可サービスを呼び出す](../../guides/access-control/authz/http.md) |

方式を順序付きチェーンで組み合わせることができます。許可または拒否のルールにマッチするとチェーンの処理が終了し、マッチしない場合は次の認可器に進むことができます。[認可の評価](../../guides/access-control/authz/authz.md)を参照してください。

EMQX 6.3.3 以降、`authorization.ignore_backend_failures` のデフォルト値は `per_security_profile` です。`legacy` プロファイルは障害が発生したバックエンドをスキップし、`hardened` プロファイルは操作を拒否します。`false` が明示的に保存されている場合、どちらのプロファイルも操作を拒否します。ルールの展開に失敗した場合の処理とアップグレード時の動作については、[認可の障害処理](../../guides/access-control/authz/authz.md#configure-authorization-failure-handling)を参照してください。

HTTP 認証器または JWT がすでにクライアントの ACL ルールを提供している場合は、[認証時に返される ACL](../../guides/access-control/authn/acl.md)を参照してください。これらのルールは設定された認可器よりも優先されます。スーパーユーザーは認可をバイパスします。

<a id="prepare-a-controlled-test"></a>

## 隔離されたテスト環境を準備する

開発用ブローカーまたは専用のテスト環境を使用します。認可チェーンやそのフォールバックポリシーを変更すると、新しい接続だけでなく接続済みのクライアントにも影響します。

1. `mqtt-user` という名前の通常の認証済みユーザーを作成するか、[パスワード認証](../../get-started/password-authentication.md)で作成したアカウントを再利用します。**Is superuser** はチェックしないでください。以下のテストではこのユーザーに認証時 ACL を付与しないでください。
2. **Access Control** -> **Authorization** を確認します。変更前に認可器、その順序と有効状態、**No Match Action**、**Deny Action**、キャッシュ設定を記録して、必要に応じて復元できるようにします。
3. **Settings** を開き、**No Match Action** を明示的に `deny` に設定します。テストでは、操作が拒否されたときに接続が閉じないように、**Deny Action** に `ignore` を使用します。
4. 同じ **Settings** パネルで **Enable Client Cache** を無効にして保存します。**Clear Client Cache** で既存のキャッシュ済み判定をクリアします。外部バックエンドを使用する場合は、外部リソースキャッシュも無効にするか、ポリシー変更ごとに両方のキャッシュをクリアします。[キャッシュの制御](../../guides/access-control/authz/authz.md#client-authorization-cache)を参照してください。
5. このテスト環境では無関係な認可器を無効化します。特にファイル認可器が有効で、最後に許可ルールがある場合、新しい認可器でマッチしないリクエストが許可される可能性があります。

`no_match = deny` は、どの認可器もマッチするルールを返さない場合にのみ操作を拒否します。同梱のファイルポリシーは `legacy` セキュリティプロファイルで、他のルールにマッチしない操作を許可します。既存のファイルも `{allow, all}.` で終わる場合があります。有効なポリシーを確認してください。フォールバックの変更だけでは許可ルールを上書きできません。

<a id="verify-authorization-rules"></a>

## 認可ルールを検証する

以下のチェックを実行する前に、[組み込みデータベース認可器を作成または設定](built-in-database.md#create-the-authorizer-in-the-dashboard)し、[サンプルのユーザー名ルールを追加](built-in-database.md#add-a-username-rule)してください。その後、このページに戻ってポリシーを検証します。

テストポリシーでは `mqtt-user` に `docs/authz/allowed/#` へのパブリッシュとサブスクライブのアクセス権限を付与します。この隔離されたテストでは、その他すべてのトピックへのアクセスは禁止されたままです。認可の理由コードを確認できるように MQTT 5 クライアントを使用してください。

以下のいずれかの方式を選択します。ローカルの学習には MQTTX CLI を使用し、グラフィカルクライアントを使用したい場合は MQTTX Desktop を選択してください。両方の方式で、許可されたメッセージの配信と拒否されたサブスクリプション・パブリッシュを確認します。CLI では拒否される操作に新しい接続を使用します。Desktop の手順では **Deny Action** が `ignore` の場合、操作が拒否された後も同じ接続が利用可能であることを検証します。

接続の成功で確認できるのは認証です。トピックアクセスを確認するには、許可された正確なペイロードと、拒否された各操作の明示的なエラーを確認してください。メッセージを受信しなかったことだけでは拒否を確認できません。

<a id="verify-with-mqttx-cli"></a>

### MQTTX CLI で検証する

これらのコマンドはクイックスタートの MQTTX CLI、MQTT 5、一時的なクイックスタートのエンドポイントとアカウントを使用します。MQTT のホストポートを変更した場合は、すべてのコマンドの `1883` を置き換えてください。別のブローカーの場合は、そのエンドポイント、認証情報、TLS 設定を使用します。

1. ターミナル 1 でサブスクライブし、`Subscribed` が表示されるまで待ちます。

   ```bash
   mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i docs-authz-sub \
     -u mqtt-user -P 'Example-only-password!' --reconnect-period 0 \
     -t 'docs/authz/allowed/#' -q 1
   ```

2. ターミナル 2 でパブリッシュし、ターミナル 1 で正確なペイロードを確認します。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i docs-authz-pub \
     -u mqtt-user -P 'Example-only-password!' --reconnect-period 0 \
     -t docs/authz/allowed/check -q 1 -m '{"test_id":"authz-allowed-001"}'
   ```

3. ターミナル 1 を実行したまま、ターミナル 2 で拒否される各サブスクリプションを試します。

   ```bash
   mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i docs-authz-denied-sub \
     -u mqtt-user -P 'Example-only-password!' --reconnect-period 0 \
     -t 'docs/authz/denied/#' -q 1
   mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i docs-authz-broad-sub \
     -u mqtt-user -P 'Example-only-password!' --reconnect-period 0 \
     -t '#' -q 1
   ```

   MQTTX CLI 1.13.0 では `Subscription negated` とコード `135` が報告されるはずです。これは `0x87` の 10 進数表記です。

4. 拒否されるパブリッシュをテストします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i docs-authz-denied-pub \
     -u mqtt-user -P 'Example-only-password!' --reconnect-period 0 \
     -t docs/authz/denied/check -q 1 -m '{"test_id":"authz-denied-001"}'
   ```

   `Publish error: Not authorized` が表示されることを確認します。メッセージを受信しなかったことだけでは、ブローカーがパブリッシュを拒否したことを確認できません。

5. `authz-allowed-002` を使用して許可されるパブリッシュを繰り返し、ターミナル 1 にその新しいペイロードが届くことを確認します。その後 Ctrl+C でサブスクライバーを停止します。

CLI での拒否チェックでは新しい接続を使用します。拒否後も同じ接続が維持されることを確認するには [MQTTX Desktop](#verify-with-mqttx-desktop) を使用してください。

<a id="verify-with-mqttx-desktop"></a>

### MQTTX Desktop で検証する

MQTTX で、ユーザー名 `mqtt-user` とその既存のパスワードを使用し、異なるクライアント ID（`docs-authz-sub` と `docs-authz-pub`）でブローカーに 2 つの接続を作成します。リスナーで必要な TLS 設定を使用してください。MQTTX Desktop 1.13.0 では **Auto Reconnect** を無効にして、維持された接続と再接続を区別できるようにします。

1. 両方のクライアントを接続します。
2. `docs-authz-sub` で `docs/authz/allowed/#` を QoS 1 でサブスクライブします。サブスクリプションが成功することを確認します。
3. `docs-authz-pub` で送信エリアのトピックとペイロードを `docs/authz/allowed/check` と `{"test_id":"authz-allowed-001"}` に置き換えます。Retain をオフにし、QoS 1 でパブリッシュします。サブスクライバーの **Received** タブで正確なペイロードを確認します。
4. `docs/authz/denied/#`、続いて `#` をサブスクライブしてみます。どちらも MQTT 5 の理由コード `0x87`（Not authorized）で失敗する必要があります。Desktop では **Failed to Subscribe** と **Not authorized (Code: 135)** が報告されます。`135` は `0x87` の 10 進数表記です。失敗後もサブスクリプションダイアログは開いたままになるため、次の操作を始める前に **Cancel** を選択してください。
5. `{"test_id":"authz-denied-001"}` を `docs/authz/denied/check` に QoS 1 でパブリッシュします。Desktop では PUBACK `0x87` に対応する **Error: Publish error: Not authorized** が報告されます。**Published** にメッセージの吹き出しが追加される場合がありますが、その記録だけではブローカーがパブリッシュを受け付けたことを確認できません。
6. どちらのクライアントも切断せずに、`{"test_id":"authz-allowed-002"}` を `docs/authz/allowed/check` にパブリッシュします。この新しいペイロードが **Received** に届くことを確認してください。**Deny Action** が `ignore` の場合、操作が拒否された後も両方の接続が維持されるはずです。

<a id="check-broker-side-results"></a>

### ブローカー側の結果を確認する

ブローカー側で確認するには、認可器の **Overview** またはクライアントトレースを確認します。このポリシーでは許可ルールがあり、他のトピックは **No Match Action** の `deny` によって拒否されます。拒否されたリクエストによって認可器の **No match** の件数が増加しますが、**Deny** の件数はゼロのままの場合があります。認可器のメトリクスはその認可器の結果を表します。チェーン全体の拒否を確認するにはクライアントのエラーまたはトレースを使用してください。

<a id="optional-verify-permissions-for-another-user"></a>

## オプション: 別のユーザーの権限を検証する

`mqtt-user` に付与された権限によって、一致する認可ルールを持たない別の認証済みユーザーが同じトピックにアクセスできないことを確認します。

`docs-other` という名前の通常の MQTT ユーザーに、別の一時的なパスワードを設定し、**Is superuser** をチェックせずに作成します。その名前がすでに存在する場合は、既存アカウントを変更せず、新しいテスト用ユーザー名を選択してください。このユーザーにトピックルールや認証時 ACL を付与しないでください。その認証情報とクライアント ID `docs-authz-other` で接続します。接続は成功するはずですが、`docs/authz/allowed/#` のサブスクリプションと `docs/authz/allowed/check` への QoS 1 のパブリッシュは拒否される必要があります。CONNECT の失敗は認証の結果であり、認可の動作を確認できません。このチェック後、テストクライアントを切断し、そのために作成した認証アカウントのみを削除します。次の演習のために `mqtt-user` とそのパスワードは保持してください。

MQTT 3.1.1、QoS 0、または **Deny Action** が `disconnect` の場合、観察できる動作は異なります。[操作拒否時の動作](../../guides/access-control/authz/authz.md)を参照してください。

<a id="next-steps"></a>

## 次のステップ

完了したらテストクライアントを切断します。一時的なテストのために設定を変更した場合は、記録した認可器、その順序と有効状態、**No Match Action**、**Deny Action**、キャッシュ設定を復元します。再接続前に影響を受けるキャッシュ済みの判定をクリアし、意図したポリシーを検証してください。まだ必要なルールとアカウントは保持し、自分で作成した不要なテストデータのみを削除してください。

- [認可器の順序変更とメトリクスの確認](../../guides/access-control/authz/authz.md#manage-authorizers)。
- [ポリシーの変更とキャッシュ済み結果の処理](../../guides/access-control/authz/authz.md#client-authorization-cache)。
- [トピックフィルター、プレースホルダー、障害時の動作の確認](../../guides/access-control/authz/authz.md)。
- [セキュリティプロファイルの選択](../../guides/access-control/security-profile.md)。
