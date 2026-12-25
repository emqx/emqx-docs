---
description: "MQTT ペイロードを Confluent Cloud の Kafka トピックに書き込み、そのトピックからレコードをコンシュームします。"
---

# MQTT メッセージを Confluent に送信する

MQTT ペイロードを Confluent Cloud の Kafka トピックに書き込み、そのトピックからレコードをコンシュームします。

<a id="before-you-begin"></a>

## 前提条件

- 稼働中の EMQX Enterprise と、コネクター、ルール、およびアクション（Sink）を作成できるダッシュボードアカウント。
- Confluent Cloud クラスター、トピック、ブートストラップアドレス、権限を付与した API キーまたは OAuth ID を準備します。専用のテスト用システムとそのアクセス権限を持つ認証情報を使用してください。
- この統合が稼働するすべての EMQX ノードからの接続を許可します。コネクターの `127.0.0.1` は EMQX ノードまたはコンテナ自身を指します。別々のコンテナでは共有ネットワークとサービス名を使用し、ホスト上のサービスにはコンテナからアクセス可能なアドレスを使用してください。
- テストコマンドを実行するマシンに [MQTTX CLI](https://mqttx.app/cli) をインストールします。以下のコマンドは、そのマシンから EMQX の MQTT リスナーに `127.0.0.1:1883` でアクセスできることを前提としています。異なる場合はリスナーのアドレス、TLS 設定、認証情報を指定します。

<a id="prepare-confluent-cloud"></a>

## Confluent Cloud を準備する

既存のクラスターで `testtopic-in` を作成します。**Cluster settings** でブートストラップエンドポイントをコピーします。トピックへの書き込み権限を持つサービスアカウントの API キーを作成します。検証用に、そのトピックのコンシューム権限を持つ別の ID を作成または使用してください。Cloud 管理 API の API キーと Kafka クラスターの API キーは互換性がありません。

[Confluent CLI](https://docs.confluent.io/confluent-cli/current/install.html) をインストールしてログインし、環境と Kafka クラスターを選択します。クラスターの API キーを対話形式で保存します。

```bash
confluent login
confluent environment list
confluent environment use '<environment-id>'
confluent kafka cluster list
confluent kafka cluster use '<cluster-id>'
confluent api-key store --resource '<cluster-id>'
confluent api-key use '<api-key>' --resource '<cluster-id>'
confluent kafka topic create testtopic-in
```

山括弧で囲まれた値をクラスターの情報に置き換えてください。キーの保存コマンドではキーとシークレットの入力が求められます。`testtopic-in` がすでに存在する場合、トピック作成はスキップしてください。

<a id="create-a-connector"></a>

## コネクターを作成する

1. EMQX ダッシュボードで **Integration** -> **Connectors** をクリックします。

2. ページ右上の **Create** をクリックし、コネクター選択ページで **Confluent Producer** を選択して **Next** をクリックします。

3. `my-confluent` などの名前と説明を入力します。この名前は Confluent Sink とコネクターの関連付けに使用され、クラスター内で一意である必要があります。

4. Confluent Cloud への接続に必要なパラメーターを設定します。
   - **Bootstrap Hosts**: Confluent Cloud のクラスター設定ページの **Endpoints** セクションにあるエンドポイント情報を入力します。EMQX 6.3.3 以降、コネクターは IPv6 のみに解決されるブローカーのホスト名と IPv6 アドレスをアドバタイズするブローカーをサポートします。`bootstrap_hosts` に IPv6 アドレスを直接入力する場合は、`[2001:db8::5]:9092` のように角括弧で囲んでください。
   - **IP Family**（`socket_opts.ip_family`）: EMQX 6.3.3 以降で利用できます。
     - **Auto**（`auto`、デフォルト）: IP アドレスを入力した場合はそのアドレスファミリーを使用します。ホスト名の場合は IPv4 を先に試し、接続に失敗したら IPv6 にフォールバックします。
     - **IPv4**（`ipv4`）: IPv4 のみで接続します。
     - **IPv6**（`ipv6`）: IPv6 のみで接続します。

   - **Authentication**: Confluent Cloud クラスターで必要な認証方式を選択します。
     - **Basic auth**: Confluent Cloud で作成した API Key と API Secret に対応する **Username** と **Password** を入力します。

     - **OAuth**: Confluent Cloud の OAuth/OIDC 設定に合わせて、トークンエンドポイント、クライアント ID、クライアントシークレットなどの OAuth パラメーターを設定します。

       OAuth の設定は Kafka コネクターと同じです。各パラメーターについては[認証方式](data-bridge-kafka-reference.md#認証方式)を参照してください。

   - **Request Timeout**: 保留中のリクエストに対する Confluent からの応答を EMQX が待機する時間を指定します。デフォルトは `30` 秒です。タイムアウトすると、EMQX は接続が無効になったと判断して接続を再確立します。この値が小さすぎると、Confluent がプロデュースリクエストを受け付けても、確認応答が遅れる場合があります。再接続後に EMQX が受け付け済みのバッチを再送し、メッセージの重複や下流のデータ量の増加につながる可能性があります。
   - Confluent Cloud では TLS を有効にしたまま、サーバー証明書を検証してください。

5. **Create** をクリックします。**Created Successfully** ダイアログで **Back to Connector List** をクリックし、コネクターのステータスが **Connected** であることを確認します。

作成したコネクターは Confluent Cloud に自動的に接続します。次に、このコネクターを使用してルールを作成し、コネクターに設定した Confluent クラスターへデータを転送します。

<a id="create-a-rule-with-confluent-sink"></a>

## Confluent Sink を使用するルールを作成する

1. EMQX ダッシュボードで **Integration** -> **Rules** をクリックします。

2. 右上の **Create** をクリックします。

3. `my_rule` などのルール ID を入力します。

4. トピック `t/#` から Confluent に MQTT メッセージを転送するには、**SQL Editor** に次の文を入力します。

   注: 独自の SQL 構文を指定する場合は、Sink に必要なすべてのフィールドが `SELECT` 句に含まれていることを確認してください。

   ```sql
   SELECT
     *
   FROM
     "t/#"
   ```

5. + **Add Action** ボタンをクリックして、ルールによってトリガーされるアクションを定義します。**Type of Action** のドロップダウンリストから `Confluent Producer` を選択し、**Action** のドロップダウンリストをデフォルトの `Create Action` のままにするか、作成済みの Confluent Producer アクションを選択します。この例では新しいアクションを作成してルールに追加します。

6. 以下の対応するテキストボックスに Sink の名前と説明を入力します。

7. **Connector** のドロップダウンリストで、先ほど作成した `my-confluent` コネクターを選択します。ドロップダウンリストの横にあるボタンをクリックすると、ポップアップで新しいコネクターをすばやく作成することもできます。必要な設定パラメーターは[コネクターを作成する](#create-a-connector)を参照してください。

8. Sink のデータ送信方法を設定します。

   - **Kafka Topic**: `testtopic-in` を入力します。EMQX v5.7.2 以降、このフィールドでは動的トピックの設定もサポートされます。詳細は [Kafka の動的トピックを設定する](data-bridge-kafka-reference.md#configure-kafka-dynamic-topics)を参照してください。
   - **Kafka Headers**: Kafka メッセージに関連するメタデータやコンテキスト情報を入力します（オプション）。プレースホルダーの値はオブジェクトである必要があります。**Kafka Header Value Encod Type** のドロップダウンリストからヘッダー値のエンコードタイプを選択できます。**Add** をクリックしてキーと値のペアを追加することもできます。
   - **Message Key**: Kafka メッセージのキー。文字列を入力します。固定文字列またはプレースホルダー（${var}）を含む文字列を使用できます。
   - **Message Value**: この例では `${payload}` を入力します。
   - **Partition Strategy**: プロデューサーが Kafka パーティションにメッセージを分散する方法を選択します。
   - **Compression**: Kafka メッセージ内のレコードを圧縮・展開するために圧縮アルゴリズムを使用するかどうかを指定します。

9. **Fallback Actions（オプション）**: メッセージ配信に失敗した場合の信頼性を向上させるため、1 つ以上のフォールバックアクションを定義できます。プライマリ Sink がメッセージの処理に失敗した場合に、これらのアクションがトリガーされます。詳細は[フォールバックアクション](delivery.md#fallback-actions)を参照してください。

10. **Advanced Settings（オプション）**: [詳細設定](confluent-sink.md#advanced-settings)を参照してください。

11. **Create** ボタンをクリックして Sink の作成を完了します。作成後、ページは **Create Rule** に戻り、新しい Sink がルールのアクションに追加されます。

12. ルール作成ページで、**Action Outputs** に Sink が表示されることを確認し、**Save** をクリックします。

<a id="verify-delivery"></a>

## 配信を検証する

1. CLI を使用するマシンで Confluent コンシューマーを起動します。

   ```bash
   confluent kafka topic consume -b testtopic-in
   ```

2. MQTT クライアントのマシンからパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -q 1 -i emqx-integration-test -t 't/1' -m '{"test_id":"confluent-001","temperature":25.6}'
   ```

   コンシュームしたレコードに `confluent-001` が含まれることを確認します。`-b` は先頭から読み取るため、過去のレコードも表示される場合があります。

<a id="advanced-settings"></a>

## 詳細設定

Confluent では Kafka プロデューサーのパーティション選択、確認応答、再試行、バッチ処理、バッファリングの設定を使用します。[プロデューサーバッファ](data-bridge-kafka-reference.md#producer-buffer)を含む共通パラメーターの仕様については、[Kafka リファレンス](data-bridge-kafka-reference.md#producer-parameters)を参照してください。

Confluent コネクターには、**Allow Auto Topic Creation**、**Connect Timeout**、**Start Timeout**、**Health Check Interval**、**Min Metadata Refresh Interval**、**Metadata Request Timeout**、ソケットの送受信バッファサイズ、**No Delay**、**TCP Keepalive** の設定もあります。クラスターとネットワークに合わせて設定してください。このチュートリアルでは事前にトピックを作成します。

**Request Timeout** は再試行上限とは独立しています。Confluent がバッチを受け付けた後、EMQX が応答を受信する前にタイムアウトした場合、バッチが再送される可能性があります。インフライトリクエスト数を増やすことでスループットを向上させると、メッセージの順序に影響する場合があります。共有バッファには容量制限があり、満杯になると古いレコードが破棄されることがあります。

<a id="if-the-record-does-not-arrive"></a>

## レコードが届かない場合

ルールのマッチ件数と失敗件数のカウンターを確認し、続いてアクションのステータスとエラーの詳細を確認します。ルールがマッチしない場合は、多くの場合、MQTT トピックと SQL フィルターが一致していません。マッチするにもかかわらず配信されない場合は、対象名、認証情報、ネットワークアクセス、ペイロードまたはスキーマのエラーを確認してください。原因を修正したら、**新しい**テスト ID でパブリッシュして Confluent 側で確認します。Connected ステータスだけでは配信を確認できません。

<a id="clean-up"></a>

## クリーンアップ

最初にテストルールを無効化し、そのアクションと、このテストだけで使用したコネクターを削除します。作成したテストレコードやリソースのみを削除してください。他のアプリケーションが使用する共有の対象システムや認証情報は保持します。検証後にローカルのテストコンテナを停止します。クラウドリソースは削除するまで料金が発生し続ける場合があります。

<a id="delivery-and-failure-behavior"></a>

## 配信と障害時の動作

[配信、バッファリング、再試行、フォールバックアクション](delivery.md)を確認してください。MQTT パブリッシュの成功、対象システムでの受け付け、アプリケーションによるコンシュームは、それぞれ異なる確認ポイントです。各境界での再試行、重複、容量制限、復旧を計画してください。
