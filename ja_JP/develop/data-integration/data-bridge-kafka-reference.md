---
description: "EMQXのKafka認証、動的トピック、パブリッシャーバッファ、コンシューマーオフセット、およびアック動作を参照します。"
---

# Kafkaインテグレーションリファレンス

認証、メッセージマッピング、パブリッシャーバッファ、コンシューマーオフセットを両方向でのセットアップを繰り返すことなく参照します。

## 範囲とフロー

ProducerコネクターとSinkはルール結果をKafkaに送信します。ConsumerコネクターとSourceはKafkaからレコードを読み取り、別のActionがそれらをMQTTに再パブリッシュします。これらは独立したフローであり、別々の認証情報とコンシューマーグループの動作を持ちます。

完全な手順については、[Send MQTT messages to Kafka](data-bridge-kafka.md) または [Receive Kafka messages in MQTT](data-bridge-kafka-receive.md) を参照してください。設定を変更する際は、デプロイメントの設定スキーマとパラメータのデフォルト値を確認してください。

## ネットワーク要件

EMQX 6.3.3以降、KafkaコネクターはIPv6ブローカー接続をサポートし、IPアドレスファミリーを選択可能です。

`bootstrap_hosts` は `[::1]:9092` のような角括弧付きIPv6アドレスを受け入れ、カンマ区切りのブローカーリストにも対応します。IPv6専用のDNS名やブローカーが広告するIPv6アドレスもサポートされます。

コネクターの **IP Family** (`socket_opts.ip_family`) 設定でアドレスファミリーを選択します。デフォルトは **Auto** (`auto`) です。IPアドレスの場合はそのアドレスファミリーを使用し、ホスト名の場合はEMQXがまずIPv4を試み、失敗した場合にIPv6にフォールバックします。接続を特定のアドレスファミリーに制限したい場合は **IPv4** (`ipv4`) または **IPv6** (`ipv6`) を選択してください。

EMQXはブートストラップホストおよびKafkaメタデータで広告されるすべてのブローカーアドレスに到達可能でなければなりません。EMQXが動作するネットワークに合わせてKafkaの `advertised.listeners` を設定してください。成功したブートストラップTCP接続はすべてのパーティションリーダーのアドレスを検証するものではありません。TLSはSASL認証とは独立して設定してください。

## 認証方式

EMQXでKafkaコネクターを作成する際、Kafkaクラスターのセキュリティ設定に応じていくつかの認証方式を選択できます：

- **None**：認証不要。

- **MSK IAM**：EMQXがAmazon EC2インスタンス上にデプロイされ、Amazon MSKクラスターに接続する場合に使用。

  この方式はAWS EC2インスタンスメタデータサービスを利用し、インスタンスに付与されたIAMポリシーに基づいて認証トークンを生成します。

  **重要なお知らせ**

  MSK IAM認証はEC2インスタンス上で動作しMSKクラスターに接続する場合のみサポートされます。EC2インスタンスメタデータサービスに依存しているためです。

  `iptables` や `nftables` でホストレベルのアウトバウンドフィルタリングを行う場合は、`169.254.169.254` への通信をブロックしないでください。EMQXはMSK IAM認証のためにインスタンスメタデータサービスにアクセスする必要があります。同様の例外は、S3、S3 Tables、DynamoDB、KinesisなどEC2インスタンスメタデータから認証情報を取得する他のAWSベースコネクターにも適用されます。[Mitigate SSRF with Rule Engine Policy and Firewall Rules](../../guides/cluster/security.md#mitigate-ssrf-with-rule-engine-policy-and-firewall-rules) を参照してください。

- **MSK IAM Roles Anywhere**：EC2外の環境（オンプレミスなど）からAmazon MSKクラスターに接続するためにAWS IAM Roles Anywhere認証ヘルパーを使用。

  この方式では認証ヘルパープロセスが `serve` モードで動作し、HTTP APIをEMQXに公開します。EMQXはこのAPIから一時的なAWS認証情報を取得し、それを用いてMSK IAM認証のSASL/OAUTHBEARERトークンを生成します。

  必須項目：

  - **Roles Anywhere Endpoint**：AWS IAM Roles Anywhere認証ヘルパーのAPIエンドポイント。スキームとポートを含む完全なHTTPエンドポイントを指定（例：`http://127.0.0.1:9911`）。
  - **AWS Region**：MSKクラスターが稼働しているAWSリージョン。

- **OAuth**：OAuth 2.0ベースの認証で、OAuthまたはOIDCをサポートするKafkaクラスター（Confluent CloudやOAuth有効化済みのセルフマネージドKafkaなど）に接続。

  EMQXはOAuth 2.0クライアントとして動作し、OAuth認可サーバーから定期的にアクセストークンを取得します。これらのトークンを使い、SASL/OAUTHBEARERメカニズムでKafkaブローカーに認証します。

  必須項目：

  - **OAuth Grant Type**：アクセストークン取得に使用するOAuth 2.0のグラントタイプ（現在は `client_credentials` のみ対応）。
  - **OAuth Token Endpoint URI**：OAuth/OIDCプロバイダーのトークンエンドポイント。EMQXはここにトークンリクエストを送信します。
  - **OAuth Client ID**：OAuth認可サーバーに登録されたクライアントID。
  - **OAuth Client Secret**：クライアントIDに対応するクライアントシークレット。トークン取得時の認証に使用。
  - **OAuth Request Scope**：（任意）OAuthプロバイダーが要求する場合、トークンリクエストに含めるスコープ。
  - **SASL Extensions**：（高度な設定、任意）

    認証時にSASL拡張として送信される追加のキー・バリュー。Confluent Cloudなど一部のKafkaプロバイダーが、以下のようなメタデータを渡すために必要とします：

    - `logicalCluster`
    - `identityPoolId`

    必要な拡張とその値はKafkaクラスターおよびOAuthプロバイダーの設定に依存します。Confluent CloudにおけるOAuth/OIDC認証の詳細は[公式ドキュメント](https://docs.confluent.io/cloud/current/security/authenticate/workload-identities/identity-providers/oauth/overview.html)を参照してください。

- **Basic Auth**：ユーザー名とパスワードによる認証。

  選択時は以下を指定してください：

  - **Mechanism**：`plain`、`scram_sha_256`、`scram_sha_512`から選択。
  - **Username** と **Password**：Kafkaクラスター認証用の資格情報。

- **Kerberos**：Kerberos GSSAPIによる認証。

  必須項目：

  - **Kerberos Principal**：認証に使用するKerberosプリンシパル。
  - **Kerberos Keytab File**：非対話認証に使用するkeytabファイルのパス。

  **重要なお知らせ**

  KerberosのkeytabファイルはすべてのEMQXノードで同じパスに配置し、EMQXサービスユーザーが読み取り権限を持つ必要があります。

## Kafka Producer Client IDの設定

Kafka Producerコネクターで `kafka_client_id` を設定すると、EMQXがKafkaにリクエストを送信する際のクライアントIDを指定できます。HOCONでは `connectors.kafka_producer.<name>.kafka_client_id` とし、`<name>` はコネクター名です。

クライアントIDはUTF-8で最大32,767バイトまで指定可能です。省略または空の場合、EMQXはコネクターのリソースIDを使用します。複数のコネクターが同じクライアントIDを共有しつつ、別々の接続を維持できます。

## Kafka動的トピックの設定

EMQX v5.7.2以降、Kafka Producer Sink設定で環境変数や変数テンプレートを使いKafkaトピックを動的に設定可能です。このセクションでは2つの動的トピック設定のユースケースを紹介します。

### 環境変数の利用

EMQX v5.7.2では、ルールエンジンのSQL処理フェーズでメッセージ内のフィールドに環境変数の値を動的に割り当てる機能が追加されました。この機能はルールエンジンの組み込みSQL関数の [getenv](rule-sql-builtin-functions.md#system-function) を使い、EMQXの環境変数を取得します。取得した変数の値はSQL処理結果に設定されます。

この機能の応用例として、Kafka SinkルールアクションのKafkaトピック設定でルール出力結果のフィールドを参照し、Kafkaトピックを設定できます。以下はその例です：

他のシステム環境変数の漏洩を防ぐため、ルールエンジンで使用する環境変数名は固定プレフィックス `EMQXVAR_` を付ける必要があります。例えば、`getenv` 関数で読み取る変数名が `KAFKA_TOPIC` の場合、環境変数名は `EMQXVAR_KAFKA_TOPIC` と設定してください。

1. Kafkaを起動し、`testtopic-in` というKafkaトピックを事前作成します。送信タスクのトピック作成手順を参照してください。

2. EMQXを起動し、環境変数を設定します。zipインストールの場合、起動時に直接環境変数を指定可能です。例として、Kafkaトピック `testtopic-in` を環境変数 `EMQXVAR_KAFKA_TOPIC` に設定します：

   ```bash
   EMQXVAR_KAFKA_TOPIC=testtopic-in bin/emqx start
   ```

3. コネクターを作成します。送信タスクのコネクター手順を参照してください。

4. Kafka Sinkルールを設定します。**SQLエディター**に以下の文を入力します：

   ```sql
   SELECT
     getenv('KAFKA_TOPIC') as kafka_topic,
     payload
   FROM
     "t/#"
   ```

5. SQLテストを有効化し、環境変数値 `testtopic-in` が正常に取得されることを確認します。

6. Kafka Producer Sinkにアクションを追加します。ルールの右側の **Action Outputs** で **Add Action** をクリックします。

   - **Connector**：先ほど作成したコネクター `my-kafka` を選択。
   - **Kafka Topic**：SQLルール出力に基づき変数テンプレート形式 `${kafka_topic}` で設定。

7. 残りの設定は [Create the Rule and Sink](data-bridge-kafka.md#create-the-rule-and-sink) を参照し、アクションフォームで **Create**、ルールメインページで **Save** を選択して完了します。

### 変数テンプレートの利用

**Kafka Topic** フィールドに静的なトピック名を設定する以外に、変数テンプレートを使って動的にトピックを生成できます。これによりメッセージ内容に基づいてKafkaトピックを構築でき、柔軟なメッセージ処理と配信が可能です。

例えば、`device-${payload.device}` のような形式を指定すると、特定デバイスからのメッセージをデバイスIDをサフィックスに持つトピック（例：`device-1`）に簡単に送信できます。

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

このキーがない場合、トピックのレンダリングに失敗し、回復不能なメッセージドロップが発生します。

また、Kafka側で解決されたすべてのトピック（例：`device-1`、`device-2` など）を事前に作成しておく必要があります。テンプレートがKafkaに存在しないトピック名に解決された場合も、回復不能なエラーによりメッセージはドロップされます。

## パブリッシャーパラメータ

以下のフィールドは設定/API名であり、ダッシュボードではSinkおよび詳細設定に分類されています。デフォルト値がない（—）場合はこの表で値を指定しません。

| パラメータ | 意味 | 6.3.1のデフォルト |
| --- | --- | --- |
| `buffer` | パブリッシャーメッセージバッファを設定。EMQXがKafkaより多くのメッセージを送信しきれない場合やKafkaがダウン時に、Kafkaパブリッシャーがメッセージをどのようにバッファするか指定。 | `—` |
| `compression` | 圧縮方式を指定。 | `no_compression` |
| `kafka_ext_headers` | メッセージヘッダーの追加キー・バリューを指定。ここで指定したペアは `kafka_headers` フィールドの値と結合されてパブリッシュされる。 | `—` |
| `kafka_header_value_encode_mode` | ヘッダーのエンコードモード。 - `none`: 文字列のみヘッダー値として追加 - `json`: ヘッダー値をJSON文字列としてエンコード | `none` |
| `kafka_headers` | メッセージヘッダーのプレースホルダー。例：`${pub_props}`。プレースホルダーの値はオブジェクト（例：`{"foo": "bar"}`）またはキー・バリュー配列（例：`[{"key": "foo", "value": "bar"}]`）である必要がある。 | `—` |
| `max_batch_age` | メッセージがパブリッシャーバッファに滞留できる最大期間。期間を超えたバッチは送信されず破棄される。接続断時のキューイング中やアック待ちメッセージにも適用。破棄されたメッセージは `dropped.expired` メトリクスにカウント。`infinity` に設定するとメッセージは期限切れにならず、送信またはバッファオーバーフローまで保持。 | `infinity` |
| `max_batch_bytes` | Kafkaメッセージバッチの最大バイト数。Kafkaブローカーの多くは1MBがデフォルト。EMQXはKafkaのメッセージエンコードオーバーヘッドを考慮し1MB未満に設定。単一メッセージが上限を超える場合は単一要素バッチとして送信。 | `896KB` |
| `max_inflight` | パーティションごとにパブリッシャーがアック待ちできるメッセージバッチの最大数。大きい値はスループット向上に寄与。ただし1を超えるとメッセージの順序入れ替わりリスクあり。 | `10` |
| `max_linger_bytes` | パーティションごとにバッチを送信せずに蓄積できる最大バイト数。 | `10MB` |
| `max_linger_time` | パーティションごとにバッチを大きくするために待機する最大時間。デフォルト `0` は待機なし（メッセージ到着即送信）でレイテンシ最適化。多少の遅延許容できる場合は設定推奨。バッチが満たされると待機終了。ディスクバッファリング時は書き込み前に待機するため、IOPS削減のため最低5ms推奨。 | `0ms` |
| `max_retries` | Kafkaがリトライ可能なエラーを返した際にメッセージバッチ送信を再試行する最大回数。初回送信とこの回数のリトライがすべて失敗するとバッチは破棄され、メッセージは失敗メトリクスにカウント。リトライカウンターはKafkaが明示的にエラーコードを返した場合のみ増加。接続断による再送は `max_batch_age` と接続回復により制御され、カウンター増加なし。`infinity` で無制限。 | `infinity` |
| `message` | メッセージレンダリング用テンプレート。 | `—` |
| `partition_count_refresh_interval` | Kafkaパーティション数増加を検知する間隔。Kafkaでパーティション数が増えた後、EMQXはこの間隔で新しいパーティションを考慮してメッセージを振り分ける。 | `60s` |
| `partition_strategy` | メッセージをパーティションに振り分ける戦略。`random`：ランダムにパーティション選択。`key_dispatch`：メッセージキーのハッシュに基づきパーティション割当、一貫性を保証。 | `random` |
| `partitions_limit` | 指定トピックのパーティション数制限。`all_partitions` はすべてのパーティションを利用。指定値がトピックのパーティション数を超えても影響なし。 | `all_partitions` |
| `query_mode` | クエリモード。オプションで `sync` または `async`。デフォルトは `async`。 | `async` |
| `reconnect_delay` | 接続断後にKafkaへの再接続を試みるまでの遅延時間。切断中もメッセージはバッファに蓄積され、バッファ制限と `max_batch_age` に従う。 | `2s` |
| `required_acks` | パーティションリーダーからのアック基準。`all_isr`：全てのインシンクレプリカからのアックを要求。`leader_only`：リーダーのみ。`none`：アック不要。 | `all_isr` |
| `sync_query_timeout` | 同期クエリのタイムアウト時間。`query_mode` が `sync` の場合に適用。 | `5s` |
| `topic` | Kafkaトピック名。テンプレート対応（例：`t-${payload.t}`）。 | `—` |

## パブリッシャーバッファ

| パラメータ | 意味 | 6.3.1のデフォルト |
| --- | --- | --- |
| `memory_overload_protection` | バッファモードが `memory` の場合に適用。高メモリ圧力時に古いバッファメッセージを破棄。高メモリ閾値は設定 `sysmon.os.sysmem_high_watermark` で定義。注意：Linuxのみ対応。 | `true` |
| `mode` | メッセージバッファモード。`memory`：すべてメモリにバッファ。EMQXノード再起動時にメッセージは失われる。`disk`：すべてディスクにバッファ。ノード再起動に耐える。`hybrid`：最初はメモリにバッファし、一定容量（`segment_bytes` 参照）超過後にディスクにオフロード。メモリモード同様、ノード再起動時にメッセージは失われる。 | `memory` |
| `per_partition_limit` | 各パーティションごとにバッファ可能な最大バイト数。この制限を超えると古いメッセージが破棄され、新しいメッセージのバッファ領域を確保。 | `256MB` |
| `segment_bytes` | バッファモードが `disk` または `hybrid` の場合に適用。ディスク上に保存するバッファファイルのサイズ。 | `10MB` |

ディスクバッファリングはドキュメント化された保存条件と再起動条件内でのみデータ保護を提供します。ノード障害、ディスク障害、バッファ満杯、配信期限切れなどの回復を保証するものではありません。

## コンシューマーパラメータ

| パラメータ | 意味 | 6.3.1のデフォルト |
| --- | --- | --- |
| `group_id` | このSourceで使用するコンシューマーグループID。省略時はSource名に基づき自動生成。 | `—` |
| `key_encoding_mode` | KafkaメッセージのキーをMQTT転送前にどのようにエンコードするか。`none`：Kafkaのキーをそのまま使用（UTF-8文字列である必要あり）。`base64`：受信キーをBase64エンコード。 | `none` |
| `max_batch_bytes` | Kafkaから1回のフェッチで取得する最大バイト数。コンシューマーはバッチ単位でメッセージを取得。最初の非空パーティションの最初のレコードバッチがこの値を超えても返されるため絶対最大値ではない。最小レイテンシには `1` を設定。 | `896KB` |
| `max_wait_time` | Kafkaブローカーがフェッチ応答を送るまでの最大待機時間。 | `1s` |
| `offset_commit_interval_seconds` | 各コンシューマーグループのオフセットコミットリクエスト間隔。 | `5s` |
| `offset_reset_policy` | コミット履歴がない、または無効な場合にコンシューマーがどのオフセットから取得を開始するか。 | `latest` |
| `topic` | 消費対象のKafkaトピック。 | `—` |
| `value_encoding_mode` | Kafkaメッセージの値をMQTT転送前にどのようにエンコードするか。`none`：Kafkaの値をそのまま使用（UTF-8文字列である必要あり）。`base64`：受信値をBase64エンコード。 | `none` |

コンシューマーレコードは `ts_type`、`topic`、`ts`、`event`、`headers`、`key`、`metadata`、`value`、`timestamp`、`offset`、`node` を公開します。Republishテンプレートで参照するすべてのフィールドを選択してください。エンコードが `none` の場合、key/valueは有効なUTF-8である必要があります。バイナリデータの場合は `base64` を使用してください。

## アック、リプレイ、および順序

- `required_acks` はKafkaブローカーのアック境界を制御し、下流の消費には影響しません。
- 短いリクエストタイムアウトは、Kafkaがバッチを受理した後でEMQXがアックを受け取る前に再接続と再送を引き起こす可能性があります。
- `max_retries` はKafkaが明示的にリトライ可能なエラーを返した回数をカウントします。接続断による再送は接続回復と `max_batch_age` により制御され、カウントされません。
- パーティションキーはパーティション選択を制約しますが、すべてのパーティション、クライアント、トピック間の順序を保証しません。`max_inflight` を1より大きくすると順序入れ替わりが発生する可能性があります。
- コンシューマーグループのコミット済みオフセットとリセットポリシーが読み取り再開位置を決定します。MQTTサブスクライバーの受信はさらに後の別のチェックポイントです。

耐久性とフォールバックポリシーを選択する前に、[shared delivery behavior](delivery.md) をご参照ください。
