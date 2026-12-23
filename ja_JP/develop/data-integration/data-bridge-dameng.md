---
description: "EMQX のルールと達夢 Sink を使って MQTT メッセージを達夢データベース（DM8）に保存します。"
---

# MQTT データを達夢データベースに書き込む

EMQX のルールと達夢 Sink を使って MQTT メッセージを[達夢データベース（DM8）](https://www.dameng.com/)に保存します。

[ルールエンジン](rules.md)がトピック `docs/dameng` のメッセージからフィールドを選択し、Sink が ODBC 経由で `SYSDBA.t_mqtt_msg` に書き込みます。ルール SQL を使用して、書き込み前にデータを変換することもできます。テストメッセージを 2 件送信し、テーブルを照会して両方の書き込みを確認します。

## 前提条件

EMQX Enterprise 7.0 以降で、Dashboard からコネクターとルールを管理できることを確認します。
`mosquitto_pub` をインストールします。例では `127.0.0.1:1883` の `docs/dameng` に認証なしで送信します。環境に合わせて接続先と認証情報を変更してください。
DM8 クライアントと各 EMQX ノードから接続できる DM8 インスタンスを用意します。テストでは `SYSDBA` を使用します。本番環境では列情報の取得と行の挿入が可能な専用ユーザーを使用し、各 SQL 例のスキーマ名を環境に合わせて変更してください。

## ODBC ドライバーのインストールと設定

各 EMQX ノードに unixODBC と DM8 ODBC ドライバーをインストールし、`/etc/odbcinst.ini` にドライバーを登録します。ライブラリのパスは環境に合わせて変更してください。

```ini
[DM8 ODBC DRIVER]
Description = ODBC DRIVER FOR DM8
Driver = /opt/dmdbms/bin/libdodbc.so
```

設定ファイルのパスとドライバーの登録を確認します。Erlang/OTP の `odbcserver` は `/etc/` から設定を読み取ります。ファイルが `/usr/local/etc/` にある場合は `/etc/` にシンボリックリンクを作成してください。

```bash
odbcinst -j
odbcinst -q -d -n "DM8 ODBC DRIVER"
```

## 書き込み先の準備

DM8 クライアントで、`SYSDBA` スキーマにテーブルを作成できるユーザーとして次の SQL を実行します。EMQX は Sink の作成時に列の型を確認するため、先にテーブルを作成します。

```sql
CREATE TABLE SYSDBA.t_mqtt_msg (
    msgid VARCHAR(64),
    topic VARCHAR(255),
    qos INTEGER,
    payload VARCHAR(1024)
);
```

## コネクターの作成

1. Dashboard で **Integration** > **Connectors** を開きます。一覧が空の場合は **DamengDB** を選択します。既存のコネクターがある場合は **Create** をクリックし、**DamengDB** を選択して **Next** をクリックします。
2. **Configuration** で次の項目を設定します。DM8 のアドレス、待受ポート、認証情報は環境に合わせて変更してください。

   | 項目 | 値 |
   | --- | --- |
   | **Connector Name** | `dameng` |
   | **ODBC DSN** | サーバーを直接指定するため空欄にします。 |
   | **Server Host** | `192.168.1.10` |
   | **Server Port** | この例では `5237`。デフォルトは `5236` です。 |
   | **ODBC Driver** | `DM8 ODBC DRIVER` |
   | **Username** | `SYSDBA` |
   | **Password** | DM8 ユーザーのパスワード |
   | **Charset** | `utf8` |

   DM8 が証明書を要求する場合、各 EMQX ノード上の証明書ディレクトリを **SSL Certificate Directory** に指定します。クライアント秘密鍵が暗号化されている場合は **SSL Certificate Password** に秘密鍵のパスワードを入力します。

3. **Advanced Settings** を開き、**Health Check Interval** をデフォルトの 15 秒から 20 秒に変更します。
4. **Test Connectivity** をクリックし、成功したら **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、一覧で `dameng` が接続済みであることを確認します。

## ルールと Sink の作成

1. **Integration** > **Rules** > **Create** を開きます。ルール ID を `write_to_dameng` に設定し、**SQL Editor** に次の SQL を入力します。

   ```sql
   SELECT id, topic, qos, payload
   FROM "docs/dameng"
   ```

2. **Add Action** をクリックし、**Type of Action** で **DamengDB** を選択します。**Action** は **Create Action** のままにします。
3. **Name** に `dameng` と入力し、**Connectors** で `dameng` を選択します。**Undefined Vars As Null** はオフのままにします。
4. **SQL Template** のテーブル名を `SYSDBA.t_mqtt_msg` に変更します。`id` は `msgid` 列に、残りのフィールドは同名の列に書き込まれます。プレースホルダーを引用符で囲まないでください。

   ```sql
   INSERT INTO SYSDBA.t_mqtt_msg(msgid, topic, qos, payload)
   VALUES (${id}, ${topic}, ${qos}, ${payload})
   ```

5. **Advanced Settings** を開き、**Query Mode** をデフォルトの非同期（`async`）から同期（`sync`）に変更します。
6. **Test Connectivity** をクリックし、成功したら **Create** をクリックします。ルール画面に戻り、アクションが追加されたことを確認して **Save** をクリックします。

## パブリッシュと確認

異なるペイロードのメッセージを QoS 0 で 2 件パブリッシュします。

```bash
mosquitto_pub -h 127.0.0.1 -p 1883 -t docs/dameng -q 0 -m 'dm8-001'
mosquitto_pub -h 127.0.0.1 -p 1883 -t docs/dameng -q 0 -m 'dm8-002'
```

DM8 クライアントでコネクターと同じインスタンスに対して次のクエリを実行します。

```sql
SELECT msgid, topic, qos, payload
FROM SYSDBA.t_mqtt_msg
WHERE topic = 'docs/dameng' AND payload IN ('dm8-001', 'dm8-002')
ORDER BY payload;
```

`dm8-001` と `dm8-002` が 1 行ずつあり、メッセージ ID が異なることを確認します。どちらもトピックは `docs/dameng`、QoS は `0` です。配信のたびに行が追加されるため、再テスト時はコマンドとクエリの両方でペイロードを変更してください。

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが未接続 | 各ノードのドライバー登録、アドレス、ポート、認証情報を確認します。 |
| ルールに一致しない | ルールが有効で、正しいブローカーの `docs/dameng` に送信しているか確認します。 |
| ルールに一致しても書き込みに失敗する | テーブルの権限、列の型、テンプレートが参照するルール出力を確認します。 |
| 行が返されない | バッチの書き込み後に再試行し、インスタンス、スキーマ、ペイロードの検索条件を確認します。 |

## テストリソースの削除

Dashboard で テストルール `write_to_dameng`を削除し、次に Sink `dameng`、最後にコネクター `dameng` を削除します。共有リソースは残してください。`SYSDBA.t_mqtt_msg` は今回のテスト専用に作成し、データが不要になった場合にのみ削除します。

## 設定オプションと配信動作

### 接続設定

| パラメータ | 説明 |
| --- | --- |
| `server` | DM8ホスト（`host`または`host:port`）。`dsn`を設定しない場合は必須。 |
| `port` | DM8ポート。デフォルトは`5236`で、`server`にポートがない場合に使用。`dsn`設定時は無視されます。 |
| `username` / `password` | ログイン認証情報。`dsn`未設定時のユーザー名は`SYSDBA`。`dsn`使用時は省略するとDSNの認証情報を使用します。 |
| `driver` | ODBCドライバ名（例: `DM8 ODBC DRIVER`、`/etc/odbcinst.ini`の設定が必要）またはドライバの`.so`絶対パス（例: `/opt/dmdbms/bin/libdodbc.so`）。 |
| `dsn` | 任意の`odbc.ini`内のDSN。`server`、`port`、`driver`、`charset`より優先されます。 |
| `charset` | 文字セット（`Charset=`に渡される、例: `utf8`）。 |
| `pool_size` | 接続プールサイズ、デフォルト`8`。 |

コネクタには`database`パラメータはありません。`server`/`port`または`dsn`でDM8インスタンスを選択し、INSERTテンプレートにスキーマ付きのテーブル名を指定します。

DSN を使う場合は各ノードの `/etc/odbc.ini` に次の設定を追加し、ファイルへのアクセスを制限します。ユーザー名やパスワードにセミコロンが含まれる場合はこの方法を使用してください。

```ini
[dm8]
Description = DM ODBC DSN
Driver = DM8 ODBC DRIVER
SERVER = 192.168.1.10
UID = SYSDBA
PWD = your-password
TCP_PORT = 5237
```

`isql dm8` を実行し、`SELECT 1;` が `1` を返すことを確認します。Dashboard の **ODBC DSN** に `dm8` と入力します。DSN の認証情報を使う場合は **Username** と **Password** を空欄にします。

### SQL テンプレートの互換性

このリリースのアクションテンプレートは、`INSERT INTO ... (columns) VALUES (...)`のみをサポートします。対象カラムを明示的に列挙し、`VALUES`内で各カラムに`${...}`プレースホルダを1つ指定してください。テーブル名とカラム名は固定値とし、SQLキーワードは大文字・小文字を区別しません。

アクションの作成・更新時に、`SELECT`、`UPDATE`、`DELETE`、`MERGE`などの文は拒否され、`Only INSERT statements are supported`というエラーが返されます。`INSERT ... SELECT`、複数のSQL文、`ON`句もサポートしていません。

単一メッセージとバッチの両方で、メッセージ値をSQLとは別のパラメータとしてバインドします。引用符、バックスラッシュ、SQLに見えるペイロードもデータとして扱い、メッセージ値によるSQLインジェクションを防ぎます。

この制限は達夢アクションのSQLテンプレートに適用されます。ルールエンジンは引き続き`SELECT`でMQTTメッセージを選択し、コネクタは固定の`SELECT 1`で接続を確認します。データベースの管理や照会は、データベースクライアントから直接実行できます。

文字、数値、真偽値、タイムスタンプのカラムをサポートします。バイナリ、CLOB/NCLOB、intervalのカラムはアクション作成時に拒否されます。カラムサイズを超える値やNULバイトを含む文字値も拒否されます。バイナリデータはBase64などのテキストに変換し、サポートする文字カラムに保存してください。

### バッチ書き込みと欠落フィールド

| パラメータ | 説明 |
| --- | --- |
| `sql` | `INSERT` SQLテンプレートのみを受け付けます。対象カラムを明示し、`VALUES`に`${...}`プレースホルダを指定します。アクション作成時にカラム型を確認します。 |
| `undefined_vars_as_null` | `true`の場合、未マッチの変数は`null`として書き込まれます。`false`（デフォルト）の場合、未マッチはエラーとして扱われます。 |
| `resource_opts.batch_size` | バッチ行数、デフォルト`100`。 |
| `resource_opts.batch_time` | バッチ集約時間、デフォルト`100ms`。 |

バッチ書き込みでは、1 回のリクエストで複数行のデータを書き込むことで、DM8 との通信の往復回数を削減できます。単一行とバッチのどちらも `odbc:param_query` を使用します。同じバッチの各行は列数をそろえてください。メッセージ値を手動でエスケープする必要はありません。

クライアントイベントを記録する場合は、別のルールで[イベントフィールド](rule-sql-events-and-fields.md)を選択し、出力に合わせて Sink テンプレートを設定します。

API でコネクター、ルール、Sink（アクション）を管理するには、[REST API](../../guides/api.md) を参照してください。EMQX Dashboard の URL に `/api-spec.html` を追加すると、使用中のバージョンのエンドポイントとパラメーターを確認できます。
