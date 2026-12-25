---
description: "MQTT の温度と湿度の測定値を QuasarDB の時系列テーブルに挿入します。"
---

# MQTT データを QuasarDB に送信する

MQTT の温度と湿度の測定値を QuasarDB の時系列テーブルに挿入します。

コネクターとルールを作成し、サンプルメッセージをパブリッシュして送信先で確認します。

<!-- Draft: The QuasarDB server was started. End-to-end acceptance requires a compatible ODBC runtime on the EMQX host. Run Publish and Verify and confirm the expected row in QuasarDB. Connector-to-destination delivery has not been verified. -->

<a id="before-you-begin"></a>

## 前提条件

- 稼働中のEMQX Enterprise環境と、コネクター、ルール、アクション（Sink）を作成できるダッシュボードアカウント。
- **すべてのEMQXノード**から送信先へのネットワークアクセスが可能で、ポート、認証、TLSの要件を満たしていること。`127.0.0.1` は現在のプロセスまたはコンテナを指し、異なるコンテナにアクセスできるのは、同じネットワークネームスペースを共有する場合に限られます。
- MQTTX CLIなどのMQTTクライアントと、以下で使用するトピックにパブリッシュする権限。CLIの例ではポート `1883` の平文ローカルリスナーを使用します。ブローカーに合わせてホスト、ポート、認証、TLSオプションを調整してください。
- テスト専用の送信先、または既存の送信先にテストデータを追加する権限。管理者アカウントでデータベースオブジェクトを作成し、コネクターにはアプリケーションアカウントを使用します。

<a id="1-prepare-the-destination"></a>

<a id="prepare-the-destination"></a>

## 送信先の準備

QuasarDB のデプロイメントを用意し、各ノードの EMQX 実行環境で ODBC ドライバーと C API ライブラリをインストールおよび登録します。ドライバーの CPU アーキテクチャと共有ライブラリの依存関係は実行環境に一致する必要があります。ARM64 データベースサーバーでも、ARM64 EMQX コンテナ内で x86 ODBC ドライバーを使用できるわけではありません。`odbc.ini` で登録済みドライバーを参照する `qdb` DSN を定義します。デプロイメントに必要なクラスターの IP アドレス、認証情報または公開鍵を指定します。ここで説明するコネクター URI には、ホスト名ではなく `qdb://127.0.0.1:2836` などの **IP アドレス**を使用します。

すべての EMQX ノードに QuasarDB C API ライブラリと、実行環境のアーキテクチャに適合する ODBC ドライバーをインストールします。ドライバーを EMQX が読み取れる永続ディレクトリに展開します。`odbcinst.ini` の `[qdb_odbc_driver]` に登録し、`Driver` と `Setup` を展開した `libqdb_odbc_driver.so` に設定します。`odbc.ini` に `[qdb]` などの DSN セクションを追加し、`Driver = qdb_odbc_driver` を指定します。コネクターの **ODBC Data Source Name** に `qdb` を入力します。インストールパッケージやプラットフォーム別の手順は [QuasarDB ODBC ドキュメント](https://doc.quasar.ai/master/user-guide/integration/odbc.html)を参照してください。

QuasarDB シェルでテスト用テーブルを作成します。

```sql
CREATE TABLE temp_hum (temp DOUBLE, hum DOUBLE);
```

<a id="2-create-the-connector"></a>

<a id="create-the-connector"></a>

## コネクターの作成

1. EMQXダッシュボードで **Integration -> Connectors -> Create** に移動します。
2. **QuasarDB** を選択し、コネクター名を `docs_quasardb` に設定します。
3. 接続設定を入力します。

   | フィールド | この手順での値 |
   | --- | --- |
   | Server URI | `qdb://<IP-address>:2836` に実際のアドレスを指定します |
   | ODBC Data Source Name | `qdb` |
   | Username / Password | 設定されている場合はユーザー名とシークレットキー |
   | Cluster Public Key | 設定されている場合はクラスターの公開鍵 |

4. **Test Connectivity** をクリックします。テストが失敗した場合は[接続テストが失敗した場合のトラブルシューティング](connector.md#troubleshoot-a-failed-connection-test)に従って再試行します。
5. テストに成功したら **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

<a id="3-create-the-rule-and-sink"></a>

<a id="create-the-rule-and-sink"></a>

## ルールとSinkの作成

1. **Integration -> Rules -> Create** に移動し、ルール ID を `docs_quasardb_send` に設定します。
2. 次のルールSQLを入力します。

   ```sql
   SELECT payload.temp AS temp, payload.hum AS hum
   FROM "t/#"
   ```

3. **Add Action** をクリックし、**QuasarDB** を選択して新しいアクション (Sink) を作成します。名前を `docs_quasardb_sink` に設定し、先ほど作成したコネクターを選択します。
4. **SQL Template** に以下の INSERT 文を設定します。**Health Check Table** を `temp_hum` に設定します。EMQX 6.3.1 ではこのアクションパラメーターを使用してテーブルの状態を確認します。

   ```sql
   INSERT INTO temp_hum($timestamp, temp, hum)
   VALUES (now(), ${temp}, ${hum})
   ```

5. Sinkを作成し、ルールを保存します。ルールのAction OutputsにSinkが表示されていることを確認してください。基本的な書き込みが成功するまでは、任意のフォールバック設定やチューニング設定を変更しないでください。

<a id="4-publish-and-verify"></a>

<a id="publish-and-verify"></a>

## パブリッシュと検証

MQTTクライアントが稼働するマシンから次のコマンドを実行します。`MQTT_HOST` にアクセス可能なブローカーアドレスを設定し、必要に応じてリスナーの認証やTLSオプションを追加してください。

```bash
MQTT_HOST=127.0.0.1
mqttx pub -h "$MQTT_HOST" -p 1883 -i docs-quasardb-001 -t t/1 -m '{"temp":27.51,"hum":41.81}'
```

QuasarDB シェルで以下を実行します。

```sql
SELECT * FROM temp_hum;
```

`temp=27.51` と `hum=41.81` を含む新しい行を探します。その時刻が今回のテストに対応することを確認し、以降のテストでは異なる値を使用します。

テストを繰り返す場合は、新しい書き込みを以前の結果と取り違えないように異なるサンプルマーカーやテスト値を使用してください。EMQXのルールとSinkの統計は障害箇所の特定に役立ちますが、完了の確認は送信先の結果に基づいて行います。

<a id="if-the-data-is-missing"></a>

## データが見つからない場合

| 症状 | 確認事項 |
| --- | --- |
| コネクターが切断されている | EMQXノードからの到達性をテストし、エンドポイント、認証情報、TLS証明書、必要なドライバー／クライアントライブラリを確認します。 |
| ルールがマッチしない | パブリッシュがこのブローカーに到達したこと、ルールが有効であること、トピックフィルターとネームスペースがこのクライアントを含むことを確認します。 |
| ルールはマッチするが書き込みが失敗する | Sinkのエラーを確認し、SQLで選択したフィールドをテンプレート変数、送信先オブジェクト名、フィールド型、アカウント権限と照合します。 |
| 送信先固有の確認事項 | ODBC DSN、ドライバーのパス、クラスターの IP アドレス、明示的な `temp` と `hum` の別名を確認します。 |

<a id="clean-up"></a>

## クリーンアップ

テスト用パブリッシャーを停止します。不要になったテストルールを無効化します。Sinkを削除する前に処理待ちリクエストと配信結果を確認し、他のアクションまたはSourceが使用していない場合に限りコネクターを削除してください。送信先のレコードやオブジェクトは、このテストで作成したもので、不要になった場合にのみ削除します。ルールを削除しても、送信先に既に書き込まれたデータは削除されません。

<a id="options-and-behavior"></a>

## オプションと動作

**EMQX 6.3.1** の場合、アクションは `INSERT INTO ... VALUES (...)` の構造を検証し、SQL のコンテキストに従って値をエスケープします。数値のプレースホルダーは引用符で囲まれません。テキストは自動的に引用符で囲まれます。また、一重引用符で明示的に囲むとテキストとして扱えます。QuasarDB のクエリ API は NUL 値をサポートしません。SQL の準備処理の動作はデータベースコネクターごとに異なります。この Sink は INSERT テンプレートをサポートし、UPDATE と DELETE のテンプレートはサポートしません。**Health Check Table** は `SHOW TABLE temp_hum` を使用してテーブルの存在を確認します。ヘルスチェックの成功後、メッセージが挿入されたことを別途確認する必要があります。

コネクターのデフォルトの接続プールサイズは `8`、接続タイムアウトは `5s`、起動タイムアウトは `5s` です。コネクターと Sink のヘルスチェック間隔はデフォルトで `15s`、ヘルスチェックタイムアウトは `60s` です。Sink のヘルスチェックジッターのデフォルトは `0ms` です。

Sink のデフォルトはバッファワーカー `16`、ワーカーごとの最大バッファ容量 `256MB`、リクエスト TTL `45s` です。デフォルトで非同期リクエストを使用し、最大 `100` 件のリクエストを処理中にできます。デフォルトのバッチサイズは `100` レコード、バッチ時間は `100ms` です。レコードを個別に送信するには **Batch Size** を `1` に設定します。

アックの境界、再試行、重複、バッファー、フォールバック動作については[配信と障害処理](delivery.md)を参照してください。サンプル手順が成功したからといって配信が保証されるわけではありません。本番環境の設定は測定した要件に基づいて選択してください。
