---
description: "セキュリティゾーン I–II の EMQX から Nari SysKeeper を経由して、ゾーン III の受信側 EMQX デプロイメントに MQTT メッセージを転送します。ゾーン III の MQTT サブスクライバーで到着を確認します。"
---

# SysKeeper 経由で MQTT メッセージを送信する

セキュリティゾーン I–II の EMQX から Nari SysKeeper を経由して、ゾーン III の受信側 EMQX デプロイメントに MQTT メッセージを転送します。ゾーン III の MQTT サブスクライバーで到着を確認します。

<a id="before-you-begin"></a>

## 前提条件

- 既存の 2 つの EMQX Enterprise デプロイメントと、各デプロイメントでコネクターとルールを管理するためのダッシュボードへのアクセス権。
- セキュリティゾーン間で設定済みの Nari SysKeeper のネットワーク経路。専用のテスト送信先と、そのアクセス権を持つ認証情報を使用します。
- このデータ統合を実行するすべての EMQX ノードから接続できるようにします。コネクター内の `127.0.0.1` は、その EMQX ノードまたはコンテナを指します。別々のコンテナの場合は共有ネットワークとサービス名を使用し、ホスト上のサービスの場合はコンテナからアクセスできるアドレスを使用します。
- テストコマンドを実行するマシンに [MQTTX CLI](https://mqttx.app/cli) をインストールします。以下のコマンドは、そのマシンから EMQX の MQTT リスナーに `127.0.0.1:1883` でアクセスできることを前提としています。異なる場合は、使用するリスナーのアドレス、TLS 設定、認証情報を指定してください。

<a id="start-a-nari-syskeeper-proxy-in-security-zone-iii"></a>

## セキュリティゾーン III で Nari SysKeeper Proxy を起動する

Nari SysKeeper を経由して MQTT メッセージを配信するには、ゾーン III でデータプロキシを有効にし、ゾーン I–II の SysKeeper Forwarder からの接続を受け入れる必要があります。

1. ダッシュボードに移動し、**Integration** -> **Connector** をクリックします。

2. ページ右上の **Create** をクリックし、**SysKeeper Proxy** を選択して **Next** をクリックします。

3. コネクター名を入力します。名前は大文字、小文字、数字を組み合わせます。例: `my_sysk_proxy`。

4. **Listen Address** をゾーン III の受信インターフェースのポート `9002` に設定します。すべてのインターフェースで待ち受ける場合にのみ `0.0.0.0:9002` を使用してください。SysKeeper Proxy は TCP リスナーを起動します。ポートが他のプロセスによって使用されておらず、ファイアウォールがこのポートへのアクセスを許可していることを確認してください。

5. 他の設定オプションはデフォルト値のままにします。

6. **Create** ボタンをクリックします。

これでセキュリティゾーン III に Nari SysKeeper Proxy が作成されました。次に Nari SysKeeper Forwarder を作成します。

<a id="create-a-connector"></a>

## コネクターの作成

1. EMQX ダッシュボードに移動し、**Integration** -> **Connector** をクリックします。

2. ページ右上の **Create** をクリックし、**SysKeeper Forwarder** を選択して **Next** をクリックします。

3. コネクター名を入力します。名前は大文字、小文字、数字を組み合わせます。例: `my_sysk`。

4. **Server** に SysKeeper プロキシサーバーのアドレスを設定します。例: `172.17.0.1:9002`。

   - アドレス `172.17.0.1` はセキュリティゾーン III に対して SysKeeper で設定された仮想 IP アドレスです。
   - ポート `9002` はセキュリティゾーン III の EMQX の SysKeeper Proxy で設定されたリスニングポートです。

5. **Create** をクリックする前に **Test Connectivity** をクリックし、コネクターが SysKeeper Proxy に接続できることを確認できます。

6. **Create** をクリックしてコネクターの作成を完了します。ポップアップダイアログで **Back to Connector List** をクリックするか、**Create Rule** をクリックしてルールと Sink を作成し、SysKeeper に転送するデータを指定します。詳細は[SysKeeper Forwarder Sink を使用したルールの作成](#create-a-rule-with-syskeeper-forwarder-sink)を参照してください。

<a id="create-a-rule-with-syskeeper-forwarder-sink"></a>

## SysKeeper Forwarder Sink を使用したルールの作成

1. EMQX ダッシュボードに移動し、**Integration -> Rules** をクリックします。

2. ページ右上の **Create** をクリックします。

3. ルール ID を入力します。例: `my_rule`。

4. SQL エディターに以下の文を入力します。これによりトピックパターン `t/#` にマッチする MQTT メッセージを転送します。

   ```sql
   SELECT
     *
   FROM
     "t/#"

   ```

   [ダッシュボードの SQL テスト](rule-get-started.md#test-the-sql-before-adding-an-action)でサンプルデータを使用してルールを確認します。

5. + **Add Action** ボタンをクリックして、ルールによってトリガーされるアクションを定義します。このアクションにより、EMQX はルールで処理されたデータを SysKeeper に送信します。

6. **Type of Action** ドロップダウンリストから `SysKeeper Forwarder` を選択します。**Action** ドロップダウンはデフォルトの `Create Action` のままにします。既存の Sink を選択することもできます。この例では新しい Sink を作成します。

7. Sink の名前を入力します。名前は大文字、小文字、数字を組み合わせます。

8. **Connector** ドロップダウンから先ほど作成した `my_sysk` を選択します。

9. 以下の設定情報を入力します。

   - **Topic**: 元の MQTT トピックを維持するには `${topic}` を入力します。
   - **QoS**: この例では `1` を入力します。
   - **Message Template**: MQTT ペイロードを維持するには `${payload}` を入力します。

10. **Fallback Actions (任意)**: メッセージ配信の失敗時の信頼性を向上させるため、1 つ以上のフォールバックアクションを定義できます。メイン Sink がメッセージの処理に失敗すると、これらのアクションがトリガーされます。詳細は[フォールバックアクション](delivery.md#fallback-actions)を参照してください。

11. **Create** をクリックして Sink の作成を完了します。**Create Rule** ページに戻ると、**Action Outputs** タブに新しい Sink が表示されます。

12. **Create Rule** ページで設定情報を確認し、**Create** ボタンをクリックしてルールを作成します。

**Integration** -> **Flow Designer** をクリックするとトポロジーを表示できます。トピック `t/#` のメッセージがルール `my_rule` で処理され、SysKeeper Forwarder を通じてパブリッシュされることを確認できます。

<a id="verify-delivery-across-the-zones"></a>

## ゾーン間の配信を確認する

1. ゾーン III で**受信側** EMQX ダッシュボードの **Diagnose -> WebSocket Client** を開きます。受信側デプロイメントのリスナーと認証情報を使って接続し、`t/test` をサブスクライブします。
2. ゾーン I–II で**送信側**デプロイメントの WebSocket Client を開き、そのデプロイメントに接続します。
3. QoS `1`、ペイロード `{"test_id":"syskeeper-001","origin":"zone-I-II"}` で `t/test` にパブリッシュします。
4. ゾーン III のサブスクライバーが同じテスト ID とペイロードを受信することを確認します。Forwarder の接続成功は中間的な確認です。

メッセージが届かない場合は、SysKeeper デバイスに設定された仮想 IP と転送ポート、ゾーン III のプロキシリスナーとファイアウォール、転送ルールを確認します。本番のセキュリティゾーン経路を変更する前に、両方のデプロイメントの管理者と確認してください。

<a id="if-the-record-does-not-arrive"></a>

## レコードが届かない場合

ルールのマッチ数と失敗数のカウンターを確認し、次にアクションの状態とエラー詳細を確認します。マッチしない場合は通常、MQTT トピックと SQL フィルターが一致していません。マッチしても配信されない場合は送信先の名前、認証情報、ネットワークアクセス、ペイロードやスキーマのエラーを確認します。原因を修正した後、**新しい**テスト ID をパブリッシュして SysKeeper 側で確認してください。Connected 状態だけでは配信を確認できません。

<a id="clean-up"></a>

## クリーンアップ

まずテストルールを無効にし、次にアクションと、このテスト専用のコネクターを削除します。作成したテストレコードやリソースのみを削除し、他のアプリケーションで使用する共有の送信先と認証情報は保持します。検証後にローカルのテストコンテナを停止します。クラウドリソースは削除されるまで課金が続く場合があります。

<a id="delivery-and-failure-behavior"></a>

## 配信と失敗時の動作

[配信、バッファリング、再試行、フォールバックアクション](delivery.md)を参照してください。MQTT のパブリッシュ成功、送信先による受け入れ、アプリケーションによる消費はそれぞれ別の確認ポイントです。これらの境界における再試行、重複、容量制限、復旧を考慮してください。

受信側プロキシが利用できない場合、処理待ちのリクエストがアクションバッファに残ることがあります。デフォルトのバッファモードは `memory_only` です。`volatile_offload` では EMQX はバッファリングされたリクエストを一時的にディスクに書き出すことができます。どちらのモードでもアクションまたはノードの再起動時に処理待ちのデータは失われます。
