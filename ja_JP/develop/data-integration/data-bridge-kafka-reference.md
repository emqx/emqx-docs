---
description: "EMQX の Kafka 認証、動的トピック、プロデューサーバッファ、コンシューマーオフセット、確認応答の動作を確認します。"
---

# Kafka データ統合リファレンス

両方向のセットアップ手順を繰り返すことなく、認証、メッセージのマッピング、プロデューサーバッファ、コンシューマーオフセットを確認できます。

<a id="scope-and-flow"></a>

## 適用範囲とデータフロー

Producer コネクターと Sink はルール結果を Kafka に送信します。Consumer コネクターと Source は Kafka からレコードを読み取り、別のアクションで MQTT に再パブリッシュします。これらは独立したフローであり、認証情報とコンシューマーグループの動作がそれぞれ異なります。

完全な手順は [MQTT メッセージを Kafka に送信する](data-bridge-kafka.md)または [Kafka メッセージを MQTT で受信する](data-bridge-kafka-receive.md)を参照してください。設定の変更時は、デプロイメントの設定スキーマに照らしてパラメーターのデフォルトを確認します。

<a id="network-requirements"></a>

## ネットワーク要件

EMQX 6.3.3 以降、Kafka コネクターは IPv6 ブローカーへの接続をサポートし、IP アドレスファミリーを選択できます。

`bootstrap_hosts` には `[::1]:9092` などの角括弧で囲んだ IPv6 アドレスを指定できます。カンマ区切りのブローカーリストでもこの形式を使用できます。IPv6 のみに解決される DNS 名やブローカーが通知する IPv6 アドレスもサポートされます。

コネクターの **IP Family** (`socket_opts.ip_family`) 設定でアドレスファミリーを選択します。デフォルトは **Auto** (`auto`) です。IP アドレスを指定した場合、EMQX はそのアドレスファミリーを使用します。ホスト名の場合はまず IPv4 を試し、接続が失敗すると IPv6 にフォールバックします。接続を特定のアドレスファミリーに制限するには **IPv4** (`ipv4`) または **IPv6** (`ipv6`) を選択します。

EMQX はブートストラップホストと Kafka メタデータで通知されるすべてのブローカーアドレスにアクセスできる必要があります。EMQX の稼働するネットワークに合わせて Kafka の `advertised.listeners` を設定します。ブートストラップの TCP 接続が成功した後も、各パーティションリーダーのアドレスへのアクセスを確認してください。TLS は SASL 認証とは個別に設定します。

<a id="authentication-method"></a>

## 認証方式

EMQX で Kafka コネクターを作成する際、Kafka クラスターのセキュリティ設定に応じて、複数の認証方式から選択できます。

- **None**: 認証は不要です。

- **MSK IAM**: EMQX が Amazon EC2 インスタンスで動作している場合に Amazon MSK クラスターに接続するための方式です。

  AWS EC2 インスタンスメタデータサービスを利用し、インスタンスに関連付けられた IAM ポリシーに基づいて認証トークンを生成します。

  **重要なお知らせ**

  MSK IAM 認証は EC2 インスタンスメタデータサービスに依存するため、EMQX が EC2 インスタンス上で実行され、MSK クラスターに接続する場合にのみサポートされます。

  `iptables` または `nftables` を使用してホストレベルの送信フィルタリングを適用する場合は、`169.254.169.254` をブロックしないでください。EMQX は MSK IAM 認証の認証情報を取得するため、インスタンスメタデータサービスにアクセスする必要があります。この例外は S3、S3 Tables、DynamoDB、Kinesis など EC2 インスタンスメタデータから認証情報を取得する他の AWS ベースのコネクターにも適用されます。[ルールエンジンポリシーとファイアウォールルールによる SSRF の軽減](../../guides/cluster/security.md#mitigate-ssrf-with-rule-engine-policy-and-firewall-rules)を参照してください。

- **MSK IAM Roles Anywhere**: AWS IAM Roles Anywhere の認証情報ヘルパーを使用し、オンプレミスなど EC2 以外の環境から Amazon MSK クラスターに接続します。

  この方法では認証情報ヘルパープロセスを `serve` モードで実行し、HTTP API を EMQX から利用できるようにする必要があります。EMQX はこの API から一時的な AWS 認証情報を取得し、MSK IAM 認証用の SASL/OAUTHBEARER トークンを生成します。

  この方式には以下の設定が必要です。

  - **Roles Anywhere Endpoint**: AWS IAM Roles Anywhere 認証情報ヘルパーが API を提供するエンドポイント。スキームとポートを含む完全な HTTP エンドポイント (例: `http://127.0.0.1:9911`) を入力します。
  - **AWS Region**: MSK クラスターが実行されている AWS リージョン。

- **OAuth**: OAuth 2.0 ベースの認証を使用し、OAuth または OIDC をサポートする Kafka クラスター (Confluent Cloud や OAuth を有効にした自己管理型 Kafka など) に EMQX を接続します。

  EMQX は OAuth 2.0 クライアントとして動作し、OAuth 認可サーバーから定期的にアクセストークンを取得します。そのトークンを SASL/OAUTHBEARER メカニズムによって Kafka ブローカーとの認証に使用します。

  この方式には以下の設定が必要です。

  - **OAuth Grant Type**: アクセストークンを取得する OAuth 2.0 のグラントタイプ。現在は `client_credentials` のみをサポートします。

  - **OAuth Token Endpoint URI**: OAuth/OIDC プロバイダーのトークンエンドポイント。EMQX はアクセストークンを取得するため、ここにトークンリクエストを送信します。

  - **OAuth Client ID**: OAuth 認可サーバーに登録されたクライアント識別子。

  - **OAuth Client Secret**: OAuth クライアント ID に関連付けられたクライアントシークレット。トークンのリクエスト時に EMQX の認証に使用します。

  - **OAuth Request Scope**: (任意) OAuth プロバイダーが要求する場合にトークンリクエストに含めるスコープ。

  - **SASL Extensions**: (詳細設定、任意)

  - 認証時に SASL 拡張として送信する追加のキーと値のペア。一部の Kafka プロバイダー (Confluent Cloud など) では、次のようなメタデータを渡すために必要です。

    - `logicalCluster`
    - `identityPoolId`

    必要な拡張と値は Kafka クラスターおよび OAuth プロバイダーの設定によって異なります。Confluent Cloud の OAuth / OIDC 認証の詳細は[公式ドキュメント](https://docs.confluent.io/cloud/current/security/authenticate/workload-identities/identity-providers/oauth/overview.html)を参照してください。
- **Basic Auth**: ユーザー名とパスワードによる認証です。

  この方式を選択した場合は以下を指定する必要があります。
  - **Mechanism**: `plain`、`scram_sha_256`、`scram_sha_512` から選択します。
  - **Username** と **Password**: Kafka クラスターの認証に使用する認証情報。

- **Kerberos**: Kerberos GSSAPI を使用した認証です。

  この方式には以下の設定が必要です。
  - **Kerberos Principal**: 認証に使用する Kerberos の識別情報。
  - **Kerberos Keytab File**: 非対話型認証に使用する keytab ファイルのパス。

  **重要なお知らせ**

  Kerberos keytab ファイルはすべての EMQX ノードで同じパスに配置する必要があり、EMQX サービスユーザーにファイルの読み取り権限が必要です。

<a id="configure-the-kafka-producer-client-id"></a>

## Kafka Producer のクライアント ID を設定する <Badge type="tip" text="6.3.4+" />

Kafka Producer コネクターに `kafka_client_id` を設定して、EMQX が Kafka にリクエストを送信する際に使用するクライアント ID を指定します。HOCON では `connectors.kafka_producer.<name>.kafka_client_id` を使用します。`<name>` はコネクター名です。

クライアント ID は UTF-8 で最大 32,767 バイトです。フィールドが省略されているか空の場合、EMQX はコネクターのリソース ID を使用します。複数のコネクターが同じクライアント ID を使用しても接続は個別に保持されます。

<a id="configure-kafka-dynamic-topics"></a>

## Kafka の動的トピックを設定する

EMQX v5.7.2 以降、Kafka Producer Sink の設定で環境変数や変数テンプレートを使用し、Kafka トピックを動的に設定できます。このセクションではこの 2 種類のユースケースを紹介します。

<a id="use-environment-variables"></a>

### 環境変数を使用する

EMQX v5.7.2 では SQL 処理時に[環境変数](../../guides/configuration/configuration.md#environment-variables)から取得した値をメッセージのフィールドに動的に割り当てる機能が導入されました。ルールエンジンの組み込み SQL 関数 [getenv](rule-sql-builtin-functions.md#system-function) を使用して EMQX の環境変数を取得し、その値を SQL 処理結果に設定します。この機能を利用すると、Kafka Sink のルールアクションでルール出力結果のフィールドを参照して Kafka トピックを設定できます。以下はその例です。

他のシステム環境変数の漏洩を防ぐため、ルールエンジンで使用する環境変数名には固定のプレフィックス `EMQXVAR_` が必要です。例えば、`getenv` 関数で読み取る変数名が `KAFKA_TOPIC` の場合、環境変数名は `EMQXVAR_KAFKA_TOPIC` に設定します。

1. Kafka を起動して `testtopic-in` という Kafka トピックを事前に作成します。送信タスクのトピック作成手順を使用してください。

2. EMQX を起動して環境変数を設定します。zip で EMQX をインストールしている場合は、起動時に環境変数を直接指定できます。例えば、Kafka トピック `testtopic-in` を環境変数 `EMQXVAR_KAFKA_TOPIC` の値に設定します。

   ```bash
   EMQXVAR_KAFKA_TOPIC=testtopic-in bin/emqx start
   ```

3. コネクターを作成します。送信タスクのコネクター作成手順を使用します。

4. Kafka Sink のルールを設定します。**SQL Editor** に以下の文を入力します。

   ```sql
   SELECT
     getenv('KAFKA_TOPIC') as kafka_topic,
     payload
   FROM
     "t/#"
   ```

5. SQL テストを有効にします。環境変数の値 `testtopic-in` が正常に取得されることを確認します。

6. Kafka Producer Sink のアクションを追加します。ルールの右側の **Action Outputs** で **Add Action** をクリックして続行します。

   - **Connector**: 先ほど作成したコネクター `my-kafka` を選択します。
   - **Kafka Topic**: SQL ルールの出力に基づいて、変数テンプレート形式 `${kafka_topic}` を使用して設定します。

7. [ルールと Sink の作成](data-bridge-kafka.md#create-the-rule-and-sink)に従って残りの設定を完了します。アクションフォームで **Create** を選択した後、ルールのメインページで **Save** を選択します。

<a id="use-variable-templates"></a>

### 変数テンプレートを使用する

**Kafka Topic** フィールドに静的なトピック名を設定するほかに、変数テンプレートを使用して動的なトピックを生成できます。メッセージの内容に基づいて Kafka トピックを構築し、柔軟なメッセージ処理と配信が可能になります。例えば、`device-${payload.device}` のような形式を指定すると、特定のデバイスからのメッセージを `device-1` などデバイス ID をサフィックスとするトピックに送信できます。

この例ではトピックを正しく生成できるよう、Kafka に送信するメッセージペイロードに `device` キーが含まれていることを確認してください。以下はペイロードの例です。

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

このキーが含まれていないとトピックの生成が失敗し、回復不能なメッセージの破棄が発生します。

`device-1`、`device-2` など、解決されるすべてのトピックを Kafka で事前に作成する必要もあります。テンプレートの解決結果が Kafka に存在しないトピック名の場合も、回復不能なエラーによりメッセージが破棄されます。

<a id="producer-parameters"></a>

## プロデューサーのパラメーター

以下のフィールドは設定/API の名前です。ダッシュボードでは Sink と詳細設定に分類されています。デフォルトが「—」の場合、この表では値を規定していません。

| パラメーター | 意味 | 6.3.1 のデフォルト |
| --- | --- | --- |
| `buffer` | プロデューサーのメッセージバッファを設定します。EMQX の送信量が Kafka の処理能力を超える場合や Kafka が停止している場合のバッファリング方法を指定します。 | `—` |
| `compression` | 圧縮方式を指定します。 | `no_compression` |
| `kafka_ext_headers` | メッセージヘッダー用にキーと値のペアを追加します。プロデュース前にこれらのペアと kafka_headers フィールドの値が結合されます。 | `—` |
| `kafka_header_value_encode_mode` | ヘッダーのエンコード方式。`none`: 文字列のみをヘッダー値として追加。`json`: ヘッダー値を JSON 文字列にエンコード。 | `none` |
| `kafka_headers` | メッセージヘッダーのプレースホルダーを指定します。例: ${pub_props}。値はオブジェクト {"foo": "bar"} またはキーと値のペアの配列 [{"key": "foo", "value": "bar"}] である必要があります。 | `—` |
| `max_batch_age` | メッセージが Kafka に送信されず破棄されるまでプロデューサーバッファにとどまる最大時間。バッチ内のすべてのメッセージがこの時間を超えた場合にのみバッチが破棄されます。キュー内のメッセージ (接続切断中を含む) と、接続切断時に確認応答を待っているメッセージの両方に適用されます。破棄されたメッセージごとに dropped.expired メトリクスが加算されます。infinity に設定すると期限切れにならず、送信されるまで、またはバッファがあふれるまで保持されます。 | `infinity` |
| `max_batch_bytes` | Kafka メッセージバッチにまとめる最大バイト数。多くの Kafka ブローカーではバッチサイズのデフォルト上限は 1 MB です。EMQX のデフォルトは Kafka のエンコードオーバーヘッド (特に個々のメッセージが小さい場合) を考慮し 1 MB 未満に設定されています。単一メッセージが上限を超えても送信されます (1 要素のバッチとして)。 | `896KB` |
| `max_inflight` | プロデューサーが確認応答を待たずに各パーティションへ送信できるメッセージバッチの最大数。増やすとスループットが向上する可能性がありますが、1 を超える値ではメッセージの順序が変わる可能性があります。 | `10` |
| `max_linger_bytes` | パーティションごとのプロデューサーが待機を終了してバッチを送信するまでに蓄積する最大バイト数。 | `10MB` |
| `max_linger_time` | パーティションごとのプロデューサーが大きなバッチにさらにメッセージをまとめるために待機する最大時間。デフォルトの `0` は待機せず到着次第送信し、メッセージングのレイテンシーを最適化します。わずかな遅延を許容できる場合、Kafka への秒間リクエスト数を減らすために待機時間を設定することを推奨します。バッチを満たすデータが蓄積されると待機は早期に終了するため、高負荷のプロデューサーは遅延しません。ディスクにバッファリングする場合はバッファへの書き込み前に待機するため、ディスク IOPS を削減するには少なくとも `5ms` を設定することを推奨します。 | `0ms` |
| `max_retries` | Kafka が再試行可能なエラー (例: パーティションリーダーの変更) を返した後、メッセージバッチの送信を再試行する最大回数。初回試行と指定回数の再試行がすべて失敗すると、バッチが破棄され、各メッセージが failed メトリクスにカウントされます。再試行カウンターは Kafka が明示的にエラーコードを返した場合にのみ増加します。接続切断に起因する再送では増加しません (max_batch_age によって制限されます)。infinity に設定すると再試行は無制限です。 | `infinity` |
| `message` | メッセージを生成するテンプレート。 | `—` |
| `partition_count_refresh_interval` | Kafka プロデューサーが増加したパーティション数を検出する間隔。Kafka でパーティション数が増加すると、EMQX は検出したパーティションを partition_strategy に従ったメッセージ振り分けの対象に追加します。 | `60s` |
| `partition_strategy` | プロデューサーがメッセージをパーティションに振り分ける方式。random: メッセージごとにランダムにパーティションを選択。key_dispatch: メッセージキーのハッシュに基づいて割り当て、同じキーのメッセージを同じパーティションに割り当てます。 | `random` |
| `partitions_limit` | 指定トピックのデータをプロデュースするパーティション数を制限します。特別な値 `all_partitions` はトピックの全パーティションを使用します。パーティション総数を超える値は効果がありません。 | `all_partitions` |
| `query_mode` | クエリモード。sync または async を指定でき、デフォルトは async です。 | `async` |
| `reconnect_delay` | 接続切断後にプロデューサーが Kafka への再接続を試みるまでの遅延。切断中もバッファの制限と max_batch_age に従ってメッセージが蓄積され続けます。 | `2s` |
| `required_acks` | パーティションリーダーの確認応答の基準。プロデューサーに確認応答を返す前にパーティションのレプリカから必要となる確認レベルを決めます。all_isr: 同期中のすべてのレプリカからの確認が必要。leader_only: パーティションリーダーの確認のみ必要。none: Kafka からの確認は不要。 | `all_isr` |
| `sync_query_timeout` | 同期クエリのタイムアウト上限。クエリモードが sync の場合にのみ適用されます。 | `5s` |
| `topic` | Kafka トピック名。テンプレート (例: `t-${payload.t}`) をサポートします。 | `—` |

<a id="producer-buffer"></a>

## プロデューサーのバッファ

| パラメーター | 意味 | 6.3.1 のデフォルト |
| --- | --- | --- |
| `memory_overload_protection` | バッファモードが memory の場合に適用されます。メモリ負荷が高い場合、EMQX は古いバッファ済みメッセージを破棄します。高メモリのしきい値は sysmon.os.sysmem_high_watermark 設定で定義します。Linux でのみ機能します。 | `true` |
| `mode` | メッセージバッファモード。memory: すべてメモリに保持し、EMQX ノードの再起動時に失われます。disk: すべてディスクに保持し、再起動後も保持されます。hybrid: 最初はメモリに保持し、一定の上限 (詳しくは segment_bytes を参照) に達するとディスクへの書き出しを開始します。memory モードと同様、ノード再起動時にメッセージが失われます。 | `memory` |
| `per_partition_limit` | パーティションごとにバッファリングできるバイト数。制限を超えると新しいメッセージ用の空き容量を確保するため古いメッセージが破棄されます。 | `256MB` |
| `segment_bytes` | disk または hybrid バッファモードに適用され、ディスク上の各バッファファイルのサイズを指定します。 | `10MB` |

ディスクバッファリングによるデータ保護は、ドキュメントに記載されたストレージと再起動の条件に限定されます。ノードやディスクの喪失、バッファの満杯、配信期限の超過から必ず回復できることを保証するものではありません。

<a id="consumer-parameters"></a>

## コンシューマーのパラメーター

| パラメーター | 意味 | 6.3.1 のデフォルト |
| --- | --- | --- |
| `group_id` | この Source で使用するコンシューマーグループ識別子。省略すると Source 名に基づく識別子が自動生成されます。 | `—` |
| `key_encoding_mode` | MQTT 経由で転送する前に Kafka メッセージのキーをエンコードする方法。none: キーをそのまま使用します。この場合、キーは有効な UTF-8 文字列である必要があります。base64: 受信したキーを Base64 エンコードします。 | `none` |
| `max_batch_bytes` | フェッチリクエストごとに Kafka から取得するバイト数。コンシューマーはメッセージをバッチで取得します。フェッチの最初の空でないパーティションの最初のレコードバッチがこの値より大きい場合でも、コンシューマーの処理を進めるためそのバッチが返されます。そのため絶対的な最大値ではありません。レイテンシーを最小にするには `1` に設定します。 | `896KB` |
| `max_wait_time` | Kafka ブローカーがフェッチレスポンスを送信するまでの最大待機時間。 | `1s` |
| `offset_commit_interval_seconds` | コンシューマーグループごとに送信する 2 つのオフセットコミットリクエスト間の時間間隔。 | `5s` |
| `offset_reset_policy` | コミット履歴が存在しないか無効になった場合に、コンシューマーがフェッチを開始するオフセットを定義します。 | `latest` |
| `topic` | 消費対象の Kafka トピック。 | `—` |
| `value_encoding_mode` | MQTT 経由で転送する前に Kafka メッセージの値をエンコードする方法。none: 値をそのまま使用し、有効な UTF-8 文字列である必要があります。base64: 受信した値を Base64 エンコードします。 | `none` |

コンシューマーのレコードは `ts_type`、`topic`、`ts`、`event`、`headers`、`key`、`metadata`、`value`、`timestamp`、`offset`、`node` を提供します。再パブリッシュテンプレートが参照するすべてのフィールドを選択してください。エンコード方式が `none` の場合、キーと値の内容は有効な UTF-8 である必要があります。バイナリデータが必要な場合は `base64` を使用します。

<a id="acknowledgment-replay-and-ordering"></a>

## 確認応答、再読み取り、順序

- `required_acks` は Kafka ブローカーの確認応答の範囲を制御します。下流での消費は別途確認する必要があります。
- Request Timeout が短いと、Kafka がバッチを受け入れた後、EMQX が確認応答を受信する前に再接続と再送がトリガーされる可能性があります。
- `max_retries` は Kafka が明示的に返す再試行可能なエラーをカウントします。接続切断時の再送は接続回復と `max_batch_age` に従います。
- パーティションキーはパーティションの選択を制約しますが、パーティション、クライアント、トピック全体の順序を保証するものではありません。`max_inflight` を 1 より大きくすると順序が変わる可能性があります。
- コンシューマーグループのコミット済みオフセットとリセットポリシーによって読み取りの再開位置が決まります。MQTT サブスクライバーでの受信はその後の独立した確認ポイントです。

耐久性とフォールバックのポリシーを選択する前に[共通の配信動作](delivery.md)を確認してください。
