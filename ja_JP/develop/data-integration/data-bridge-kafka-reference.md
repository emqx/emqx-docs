---
description: "EMQXのKafka認証、動的トピック、パブリッシャーバッファ、コンシューマーオフセット、およびアック動作を参照します。"
---

# Kafka統合リファレンス

認証、メッセージマッピング、パブリッシャーバッファ、コンシューマーオフセットを両方向で設定を繰り返すことなく参照します。

## 範囲とフロー

ProducerコネクターとSinkはルール結果をKafkaに送信します。ConsumerコネクターとSourceはKafkaからレコードを読み取り、別のActionがそれらをMQTTに再パブリッシュします。これらは独立したフローであり、認証情報やコンシューマーグループの動作も別々です。

完全な手順については、[Send MQTT messages to Kafka](data-bridge-kafka.md) または [Receive Kafka messages in MQTT](data-bridge-kafka-receive.md) を参照してください。設定変更時は、デプロイメントの設定スキーマとパラメーターのデフォルト値を必ず確認してください。

## ネットワーク要件

EMQX 6.3.3以降、KafkaコネクターはIPv6ブローカー接続をサポートし、IPアドレスファミリーを選択可能です。

`bootstrap_hosts` は `[::1]:9092` のような角括弧付きIPv6アドレスを受け入れ、カンマ区切りのブローカーリストにも対応します。IPv6専用のDNS名やブローカーが広告するIPv6アドレスもサポートされています。

コネクターの **IP Family** (`socket_opts.ip_family`) 設定でアドレスファミリーを選択します。デフォルトは **Auto** (`auto`) です。IPアドレスの場合はそのファミリーを使用し、ホスト名の場合はIPv4を優先し、失敗時にIPv6にフォールバックします。接続を特定のファミリーに限定するには **IPv4** (`ipv4`) または **IPv6** (`ipv6`) を選択してください。

EMQXはブートストラップホストおよびKafkaメタデータで広告されるすべてのブローカーアドレスに到達可能である必要があります。EMQXが動作するネットワークに合わせてKafkaの `advertised.listeners` を設定してください。ブートストラップTCP接続が成功してもすべてのパーティションリーダーのアドレスが検証されるわけではありません。TLSはSASL認証とは独立して設定してください。

## 認証方式

EMQXでKafkaコネクターを作成する際、Kafkaクラスターのセキュリティ設定に応じて以下の認証方式を選択できます。

- **None**：認証不要。

- **MSK IAM**：EMQXがAmazon EC2インスタンス上で動作し、Amazon MSKクラスターに接続する場合に使用。

  この方式はAWS EC2インスタンスメタデータサービスを利用し、インスタンスに紐づくIAMポリシーに基づく認証トークンを生成します。

  **重要なお知らせ**

  MSK IAM認証は、EC2インスタンス上で動作しMSKクラスターに接続する場合のみサポートされます。EC2インスタンスメタデータサービスに依存しているためです。

  `iptables` や `nftables` でホストレベルのアウトバウンドフィルタリングを行う場合、`169.254.169.254` へのアクセスをブロックしないでください。EMQXはMSK IAM認証のためにインスタンスメタデータサービスにアクセスする必要があります。同様の例外は、S3、S3 Tables、DynamoDB、Kinesisなど、EC2インスタンスメタデータから認証情報を取得する他のAWSベースのコネクターにも適用されます。[Mitigate SSRF with Rule Engine Policy and Firewall Rules](../../guides/cluster/security.md#mitigate-ssrf-with-rule-engine-policy-and-firewall-rules) を参照してください。

- **MSK IAM Roles Anywhere**：EC2外の環境（オンプレミスなど）からAmazon MSKクラスターに接続する場合に、AWS IAM Roles Anywhere認証ヘルパーを使用。

  この方式では、認証ヘルパープロセスを `serve` モードで起動し、HTTP APIをEMQXに公開する必要があります。EMQXはこのAPIから一時的なAWS認証情報を取得し、MSK IAM認証用のSASL/OAUTHBEARERトークンを生成します。

  必須項目：

  - **Roles Anywhere Endpoint**：AWS IAM Roles Anywhere認証ヘルパーがAPIを提供するエンドポイント。スキームとポートを含む完全なHTTPエンドポイントを指定（例：`http://127.0.0.1:9911`）。
  - **AWS Region**：MSKクラスターが稼働するAWSリージョン。

- **OAuth**：OAuth 2.0ベースの認証で、OAuthまたはOIDCをサポートするKafkaクラスター（Confluent CloudやOAuth有効化済みのセルフマネージドKafkaなど）に接続。

  EMQXはOAuth 2.0クライアントとして動作し、OAuth認可サーバーから定期的にアクセストークンを取得します。これらのトークンを用いてSASL/OAUTHBEARERメカニズムでKafkaブローカーに認証します。

  必須項目：

  - **OAuth Grant Type**：アクセストークン取得に使用するOAuth 2.0のグラントタイプ（現状は `client_credentials` のみ対応）。
  - **OAuth Token Endpoint URI**：OAuth/OIDCプロバイダーのトークンエンドポイント。トークン取得リクエストを送信。
  - **OAuth Client ID**：OAuth認可サーバーに登録されたクライアントID。
  - **OAuth Client Secret**：トークン取得時にEMQXを認証するためのクライアントシークレット。
  - **OAuth Request Scope**：（任意）トークンリクエストに含めるスコープ。
  - **SASL Extensions**：（高度な設定、任意）

    認証時にSASL拡張として送信する追加のキー・バリュー。Confluent Cloudなど一部のKafkaプロバイダーで、以下のようなメタデータを渡すために必要です：

    - `logicalCluster`
    - `identityPoolId`

    必要な拡張と値はKafkaクラスターおよびOAuthプロバイダーの設定に依存します。Confluent CloudのOAuth/OIDC認証の詳細は[公式ドキュメント](https://docs.confluent.io/cloud/current/security/authenticate/workload-identities/identity-providers/oauth/overview.html)を参照してください。

- **Basic Auth**：ユーザー名とパスワードによる認証。

  選択時は以下を指定：

  - **Mechanism**：`plain`、`scram_sha_256`、`scram_sha_512`から選択。
  - **Username** と **Password**：Kafkaクラスター認証用の資格情報。

- **Kerberos**：Kerberos GSSAPI認証。

  必須項目：

  - **Kerberos Principal**：認証に使用するKerberosプリンシパル。
  - **Kerberos Keytab File**：非対話認証に用いるkeytabファイルのパス。

  **重要なお知らせ**

  Kerberos keytabファイルはすべてのEMQXノードで同じパスに配置し、EMQXサービスユーザーが読み取り権限を持つ必要があります。

## Kafka Producer Client IDの設定 <Badge type="tip" text="6.3.4+" />

Kafka Producerコネクターで `kafka_client_id` を設定すると、EMQXがKafkaへリクエストを送信する際のクライアントIDを指定できます。HOCON形式では `connectors.kafka_producer.<name>.kafka_client_id` に設定します。`<name>` はコネクター名です。

クライアントIDはUTF-8で最大32,767バイトまで指定可能です。省略または空の場合、EMQXはコネクターのリソースIDを使用します。複数のコネクターが同じクライアントIDを共有しつつ、接続は別々に維持可能です。

## Kafka動的トピックの設定

EMQX v5.7.2以降、Kafka Producer Sink設定で環境変数や変数テンプレートを使い、Kafkaトピックを動的に設定できます。本節ではこれら2つのユースケースを紹介します。

### 環境変数の利用

EMQX v5.7.2では、ルールエンジンのSQL処理段階でメッセージ内のフィールドに環境変数の値を動的に割り当てる機能が追加されました。この機能はルールエンジンの組み込みSQL関数の [getenv](rule-sql-builtin-functions.md#system-function) を用いてEMQXの環境変数を取得します。取得した変数値はSQL処理結果に設定されます。

この機能を応用し、Kafka SinkルールアクションのKafkaトピック設定にルール出力結果のフィールドを参照してトピックを指定できます。以下はその例です。

他のシステム環境変数の漏洩を防ぐため、ルールエンジンで使用する環境変数名は固定プレフィックス `EMQXVAR_` を付ける必要があります。例えば、`getenv` 関数で読み取る変数名が `KAFKA_TOPIC` の場合、環境変数名は `EMQXVAR_KAFKA_TOPIC` としてください。

1. Kafkaを起動し、`testtopic-in` というKafkaトピックを事前作成します。送信タスクのトピック作成手順を参照してください。

2. EMQXを起動し、環境変数を設定します。zipインストールの場合、起動時に直接環境変数を指定可能です。例としてKafkaトピック `testtopic-in` を環境変数 `EMQXVAR_KAFKA_TOPIC` に設定：

   ```bash
   EMQXVAR_KAFKA_TOPIC=testtopic-in bin/emqx start
   ```

3. コネクターを作成します。送信タスクのコネクター手順を参照してください。

4. Kafka Sinkルールを設定し、**SQLエディター**に以下の文を入力します：

   ```sql
   SELECT
     getenv('KAFKA_TOPIC') as kafka_topic,
     payload
   FROM
     "t/#"
   ```

5. SQLテストを有効にし、環境変数値 `testtopic-in` が正しく取得されていることを確認します。

6. Kafka Producer Sinkにアクションを追加します。ルール右側の **Action Outputs** で **Add Action** をクリックします。

   - **Connector**：先ほど作成したコネクター `my-kafka` を選択。
   - **Kafka Topic**：SQLルール出力の変数テンプレート形式 `${kafka_topic}` で設定。

7. 残りの設定は [Create the Rule and Sink](data-bridge-kafka.md#create-the-rule-and-sink) を参照し、アクションフォームで **Create**、ルールメインページで **Save** を選択して完了します。

### 変数テンプレートの利用

**Kafka Topic** フィールドに静的なトピック名を設定する以外に、変数テンプレートを使って動的にトピックを生成できます。これによりメッセージ内容に基づいたKafkaトピックの構築が可能となり、柔軟なメッセージ処理や振り分けが実現します。

例えば、`device-${payload.device}` のような形式を指定すると、特定デバイスからのメッセージをデバイスIDを付加したトピック（例：`device-1`）に簡単に送信できます。

この例では、Kafkaに送信するメッセージのペイロードに `device` キーが含まれている必要があります。以下は例のペイロードです：

```json
{
    "topic": "t/devices/data",
    "payload": {
        "device": "1",
        "temperature": 25.6,
        "humidity": 60.2
    }
}
```

このキーが含まれていないとトピックのレンダリングに失敗し、メッセージは回復不能なドロップとなります。

また、`device-1`、`device-2` など、テンプレートで解決されるすべてのトピックをKafkaに事前作成しておく必要があります。Kafkaに存在しないトピック名に解決された場合も、メッセージは回復不能なドロップとなります。

## パブリッシャーパラメーター

以下のフィールドは設定名/API名です。ダッシュボードではSinkや詳細設定に分類されています。デフォルト値がない（—）場合、この表で値は指定されていません。

| パラメーター | 意味 | 6.3.1のデフォルト |
| --- | --- | --- |
| `buffer` | パブリッシャーメッセージバッファの設定。EMQXがKafkaの処理速度を上回るメッセージを送信する際やKafkaがダウン時にメッセージをどのようにバッファするか指定。 | `—` |
| `compression` | 圧縮方式の指定。 | `no_compression` |
| `kafka_ext_headers` | メッセージヘッダーに追加するキー・バリューペア。`kafka_headers` フィールドの値と組み合わせてパブリッシュ時に使用。 | `—` |
| `kafka_header_value_encode_mode` | ヘッダーのエンコード方式。 - `none`：文字列のみをヘッダー値として追加 - `json`：ヘッダー値をJSON文字列としてエンコード | `none` |
| `kafka_headers` | メッセージヘッダー用のプレースホルダー。例：`${pub_props}`。プレースホルダーの値はオブジェクト（`{"foo": "bar"}`）またはキー・バリューペア配列（`[{"key": "foo", "value": "bar"}]`）である必要あり。 | `—` |
| `max_batch_age` | メッセージがパブリッシャーバッファに滞留できる最大時間。期限切れの場合は送信せず破棄。バッチ内のすべてのメッセージがこの時間を超えた場合にバッチ全体が破棄される。接続断中のキューイングやアック待ちも含む。破棄されたメッセージは `dropped.expired` メトリクスにカウント。`infinity` 設定でメッセージは期限切れなし（送信されるかバッファオーバーフローまで保持）。 | `infinity` |
| `max_batch_bytes` | Kafkaメッセージバッチの最大バイト数。多くのKafkaブローカーは1MBがデフォルト上限。EMQXはKafkaのメッセージエンコードオーバーヘッドを考慮し1MB未満に設定。単一メッセージが上限を超える場合は単一要素バッチとして送信。 | `896KB` |
| `max_inflight` | パーティションごとにパブリッシャーが送信可能な未アックバッチ数の最大。大きい値はスループット向上に寄与。ただし1超はメッセージの順序入れ替わりリスクあり。 | `10` |
| `max_linger_bytes` | パーティションごとにバッチを蓄積する最大バイト数。これを超えると待機をやめてバッチ送信。 | `10MB` |
| `max_linger_time` | パーティションごとにバッチを大きくするために待機する最大時間。デフォルト `0` は待機なし（到着次第送信）、レイテンシ最適化。多少の遅延を許容できる場合は設定推奨。待機はバッチが満杯になれば早期終了し、負荷の高いパブリッシャーは遅延しない。ディスクバッファリング時は書き込み前の待機なので、IOPS削減のため最低 `5ms` 設定推奨。 | `0ms` |
| `max_retries` | Kafkaからリトライ可能なエラー応答を受けた際の再送最大回数。初回送信とこの回数の再試行がすべて失敗するとバッチは破棄され、各メッセージは失敗メトリクスにカウント。リトライカウンターはKafkaの明示的なエラー応答時のみ増加。接続断による再送は増加しない（`max_batch_age` と接続回復により制御）。`infinity` 設定で無制限リトライ。 | `infinity` |
| `message` | メッセージレンダリング用テンプレート。 | `—` |
| `partition_count_refresh_interval` | Kafkaプロデューサーがパーティション数増加を検知する間隔。Kafkaでパーティション数が増加した後、EMQXはこの間隔で検知し、`partition_strategy` に従いメッセージ振り分けに反映。 | `60s` |
| `partition_strategy` | メッセージをパーティションに振り分ける戦略。`random`：ランダムにパーティション選択。`key_dispatch`：メッセージキーのハッシュに基づき一貫したパーティション割り当て。 | `random` |
| `partitions_limit` | 指定トピックに対してデータを送信するパーティション数の制限。`all_partitions` は全パーティションを使用。指定値がパーティション総数を超えても影響なし。 | `all_partitions` |
| `query_mode` | クエリモード。オプションで `sync` または `async`。デフォルトは `async`。 | `async` |
| `reconnect_delay` | 接続断後、プロデューサーがKafkaに再接続を試みるまでの遅延時間。切断中もメッセージはバッファに蓄積されるが、バッファ制限と `max_batch_age` の影響を受ける。 | `2s` |
| `required_acks` | パーティションリーダーからのアック基準。パーティションレプリカからの確認レベルを指定。`all_isr`：全てのインシンクレプリカからのアックを要求。`leader_only`：リーダーのみのアック。`none`：アック不要。 | `all_isr` |
| `sync_query_timeout` | 同期クエリのタイムアウト時間。`query_mode` が `sync` の場合に適用。 | `5s` |
| `topic` | Kafkaトピック名。テンプレート対応（例：`t-${payload.t}`）。 | `—` |

## パブリッシャーバッファ

| パラメーター | 意味 | 6.3.1のデフォルト |
| --- | --- | --- |
| `memory_overload_protection` | バッファモードが `memory` の場合に適用。EMQXは高メモリ圧迫時に古いバッファメッセージを破棄。高メモリ閾値は設定 `sysmon.os.sysmem_high_watermark` で定義。注意：Linuxのみ対応。 | `true` |
| `mode` | メッセージバッファモード。`memory`：すべてメモリにバッファ。EMQXノード再起動時にメッセージは失われる。`disk`：すべてディスクにバッファ。ノード再起動後もメッセージ保持可能。`hybrid`：メモリにバッファし、一定容量（`segment_bytes` 設定参照）を超えるとディスクにオフロード。メモリモード同様、ノード再起動時にメッセージは失われる。 | `memory` |
| `per_partition_limit` | 各パーティションごとにバッファ可能な最大バイト数。超過時は古いメッセージを破棄し新規メッセージのバッファ領域を確保。 | `256MB` |
| `segment_bytes` | バッファモードが `disk` または `hybrid` の場合に適用。ディスク上に保存するバッファファイルのサイズ。 | `10MB` |

ディスクバッファリングは、ドキュメント化された保存条件や再起動条件の範囲内でのみデータ保護を提供します。ノード障害、ディスク障害、バッファ満杯、配信期限切れなどの回復を保証するものではありません。

## コンシューマーパラメーター

| パラメーター | 意味 | 6.3.1のデフォルト |
| --- | --- | --- |
| `group_id` | このSourceで使用するコンシューマーグループID。省略時はSource名に基づく自動生成。 | `—` |
| `key_encoding_mode` | KafkaメッセージのキーをMQTT転送前にどのようにエンコードするか。`none`：Kafkaのキーをそのまま使用（UTF-8有効文字列である必要あり）。`base64`：受信したキーをBase64エンコード。 | `none` |
| `max_batch_bytes` | Kafkaからのフェッチリクエストで取得する最大バイト数。コンシューマーはバッチ単位でメッセージを取得。最初の非空パーティションの最初のレコードバッチがこの値を超えても返されるため、絶対最大値ではない。最小レイテンシを求める場合は `1` に設定。 | `896KB` |
| `max_wait_time` | Kafkaブローカーがフェッチ応答を返すまでの最大待機時間。 | `1s` |
| `offset_commit_interval_seconds` | コンシューマーグループごとにオフセットコミット要求を送信する間隔。 | `5s` |
| `offset_reset_policy` | コミット履歴がないか無効な場合にコンシューマーがどのオフセットから取得を開始するか。 | `latest` |
| `topic` | 消費対象のKafkaトピック。 | `—` |
| `value_encoding_mode` | Kafkaメッセージの値をMQTT転送前にどのようにエンコードするか。`none`：Kafkaの値をそのまま使用（UTF-8有効文字列である必要あり）。`base64`：受信した値をBase64エンコード。 | `none` |

コンシューマーレコードは `ts_type`、`topic`、`ts`、`event`、`headers`、`key`、`metadata`、`value`、`timestamp`、`offset`、`node` を公開します。Republishテンプレートで参照するすべてのフィールドを選択してください。エンコードが `none` の場合、キー/値は有効なUTF-8である必要があります。バイナリデータの場合は `base64` を使用してください。

## アック、リプレイ、および順序制御

- `required_acks` はKafkaブローカーのアック境界を制御し、下流の消費には影響しません。
- 短いRequest Timeoutは、Kafkaがバッチを受理した後でEMQXがアックを受信する前に再接続と再送を引き起こす可能性があります。
- `max_retries` はKafkaの明示的なリトライ可能エラー応答のみをカウントします。接続断による再送は接続回復と `max_batch_age` によって制御されます。
- パーティションキーはパーティション選択を制約しますが、すべてのパーティション、クライアント、トピック間での順序を保証しません。`max_inflight` を1より大きくすると順序入れ替わりが起こる可能性があります。
- コンシューマーグループのコミット済みオフセットとリセットポリシーが読み取り再開位置を決定します。MQTTサブスクライバーの受信はさらに後の別のチェックポイントです。

耐久性とフォールバックポリシーを選択する前に、[shared delivery behavior](delivery.md) をご確認ください。
