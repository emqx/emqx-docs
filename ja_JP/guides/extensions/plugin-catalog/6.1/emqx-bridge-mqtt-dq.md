# MQTT ブリッジ（ディスクキュー付き）

このプラグインを使用すると、ローカルの MQTT メッセージを別の MQTT ブローカーに転送し、ディスクバッファを利用してレジリエンスを向上させることができます。

## 特長

- ブリッジごとのディスクバッファリング。
- リモートブローカーが利用できない場合の自動リトライ。
- `${topic}` を使ったトピック書き換え対応。
- 1つのプラグインで複数のブリッジを設定可能。
- 設定の更新はブリッジ単位で適用（変更のないブリッジは稼働継続）。

## 動作概要

1. ローカルのパブリッシュが各ブリッジの `filter_topic` とマッチするか判定。
2. マッチしたメッセージをディスクキューのパーティションに追記。
3. キューに溜まったメッセージをリモートブローカーにパブリッシュ。
4. ネットワークや接続障害でパブリッシュに失敗した場合は自動でリトライ。
5. キューパーティションが `queue.max_total_bytes` を超えた場合、そのパーティション内の最も古いレコードが破棄される。

## 設定

EMQX ダッシュボード（推奨）またはプラグイン設定ファイルから設定します。

本番環境では、まず1つのブリッジでトラフィックを検証し、その後スケールアウトしてください。

### 設定ファイルの場所

関連する設定ファイルの場所は以下の2つです：

- インストール済みプラグインパッケージ内のデフォルトファイル：
  - docker インストール例（バージョン `0.2.0`）：
    `/opt/emqx/plugins/emqx_bridge_mqtt_dq-0.2.0/emqx_bridge_mqtt_dq-0.2.0/priv/config.hocon`
  - deb/rpm インストール例（バージョン `0.2.0`）：
    `/usr/lib/emqx/plugins/emqx_bridge_mqtt_dq-0.2.0/emqx_bridge_mqtt_dq-0.2.0/priv/config.hocon`

- EMQX がダッシュボードや API 経由で設定保存後に管理する永続化されたプラグイン設定ファイル：
  - docker：
    `/opt/emqx/data/plugins/emqx_bridge_mqtt_dq/config.hocon`
  - deb/rpm：
    `/var/lib/emqx/plugins/emqx_bridge_mqtt_dq/config.hocon`

`priv/config.hocon` はパッケージに含まれるデフォルトテンプレートです。  
`data/plugins/.../config.hocon` は EMQX が設定変更を保存後に使用する永続化設定ファイルの場所です。

### クイックスタート（ダッシュボード）

1. プラグインを有効化します。  
2. `remotes` に再利用可能なリモートを1つ追加します。  
3. `bridges` にブリッジを1つ追加します。  
4. `remote`、`filter_topic`、`remote_topic` を設定します。  
5. 保存してリモートへの配信を検証します。  
6. ベースライン検証後にキューやプール設定を調整します。

### 例

```hocon
bridges {
  to-cloud {
    enable = true
    remote = cloud
    proto_ver = "v4"
    keepalive_s = 60
    pool_size = 4
    filter_topic = "devices/#"
    remote_topic = "fwd/${topic}"
    remote_qos = "${qos}"
    remote_retain = "${retain}"
    queue {
      seg_bytes = "100MB"
      max_total_bytes = "1GB"
    }
  }
}

remotes {
  cloud {
    server = "cloud-broker.example.com:8883"
    username = "bridge_user"
    password = "secret"
    ssl {
      enable = true
      verify = verify_none
      # cacertfile = "/path/to/ca.pem"
      # certfile = "/path/to/client-cert.pem"
      # keyfile = "/path/to/client-key.pem"
    }
  }
}
```

### 環境変数の置換

設定ファイル内の任意の文字列値は `${EMQXDQ_*}` 形式で OS の環境変数を参照できます。  
`EMQXDQ_` プレフィックスの付いた変数のみ解決され、他の `${...}` パターン（例：`remote_topic` 内の `${topic}`）はそのまま残ります。  
値全体がプレースホルダーである必要があり、部分的な文字列補間（例：`"prefix-${EMQXDQ_VAR}-suffix"`）はサポートされません。

**制限:** `${EMQXDQ_*}` の置換は文字列型のフィールド（例：`server`、`username`、`password`）のみ対応し、boolean 型（`enable`）、整数型（`pool_size`、`keepalive_s`）には使用できません。

例：

```hocon
remotes {
  cloud {
    server = "${EMQXDQ_REMOTE_SERVER}"
    username = "${EMQXDQ_REMOTE_USER}"
    password = "${EMQXDQ_REMOTE_PASSWORD}"
  }
}
```

環境変数が設定されていない場合、プラグインはエラーをログに出力し、元の `${EMQXDQ_...}` 文字列をリテラル値として保持します。  
これにより接続失敗（例：`"${EMQXDQ_REMOTE_SERVER}"` への接続試行）が発生し、ログやステータス API で設定ミスが明示されます。

> **警告 — 動的設定更新とノードローカル環境変数**  
> 環境変数は設定をパースするノード上で解決されます。EMQX ダッシュボード、REST API、CLI でプラグイン設定を更新すると、設定テキストは永続化され、クラスタ内の全ノードで再パースされます。  
> ノードごとに環境変数の値が異なる（または存在しない）場合、ノードごとに異なる実効設定となります。  
> そのため、**クラスタ内の全ノードで同一の環境変数が設定されている場合を除き、ダッシュボードや API、CLI 経由の設定更新で `${EMQXDQ_...}` の置換を使用しないでください。**  
> ノードローカルなシークレットは、設定ファイルを直接編集してプラグインをリロードするか、Kubernetes ConfigMaps/Secrets のように全ノードで同一にマウントされる仕組みを利用してください。

### 設定リファレンス

#### トップレベル

| フィールド | 型   | デフォルト | 説明                              |
|------------|------|------------|----------------------------------|
| `bridges`  | map  | `{}`       | ブリッジ名をキーとするブリッジ設定のマップ。 |
| `remotes`  | map  | `{}`       | 再利用可能なリモートブローカー定義のマップ。 |

#### ブリッジ（`bridges.<name>`）

| フィールド              | 型       | デフォルト               | 説明                                                                                     |
|------------------------|----------|-------------------------|------------------------------------------------------------------------------------------|
| `enable`               | boolean  | `true`                  | このブリッジを有効または無効にする。                                                    |
| `remote`               | string   | —                       | `remotes` 内のリモートブローカー定義名。                                               |
| `proto_ver`            | string   | `"v4"`                  | MQTT プロトコルバージョン。`v3`、`v4`、`v5` のいずれか。                              |
| `clientid_prefix`      | string   | `"emqx-dq-<name>-"`     | 自動生成される MQTT クライアントIDのプレフィックス。各接続にユニークなインデックスが付与される（例：`emqx-dq-mybridge-0`）。省略可。 |
| `keepalive_s`          | integer  | `60`                    | MQTT のキープアライブ間隔（秒）。                                                        |
| `pool_size`            | integer  | `4`                     | リモートブローカーへの MQTT 接続数。                                                    |
| `buffer_pool_size`     | integer  | `4`                     | ブリッジごとのディスクキューバッファワーカー数。下記の警告を参照してください。          |
| `filter_topic`         | string   | —                       | ローカルトピックのフィルターパターン。`+` と `#` のワイルドカードをサポート。           |
| `remote_topic`         | string   | —                       | 転送先トピックのテンプレート。元のトピックは `${topic}` で参照可能。                    |
| `enqueue_timeout_ms`   | integer  | `5000`                  | ディスクキューへの書き込み確認待ちの最大ブロック時間（ms）。QoS > 0 の場合のみ適用。QoS 0 は常に非同期。 |
| `max_inflight`         | integer  | `32`                    | リモートブローカーごとの未アックメッセージ最大数。ディスクキューからの一括ポップサイズと emqtt の送信ウィンドウを制御。 |
| `remote_qos`           | string   | `"${qos}"`              | リモートブローカーへのパブリッシュ時の QoS レベル（`"0"`、`"1"`、`"2"`）。デフォルトの `"${qos}"` は元のメッセージの QoS を維持。 |
| `remote_retain`        | string   | `"${retain}"`           | リモートブローカーへのパブリッシュ時のリテインフラグ（`"true"`、`"false"`）。デフォルトの `"${retain}"` は元のメッセージのリテインフラグを維持。 |
| `max_publish_retries`  | integer  | `-1`                    | メッセージごとのパブリッシュリトライ最大回数。`-1` は無限リトライ。失敗した PUBACK や接続断で1回分消費。 |

#### リモート（`remotes.<name>`）

| フィールド          | 型       | デフォルト       | 説明                                                        |
|--------------------|----------|-----------------|-------------------------------------------------------------|
| `server`           | string   | —               | リモート MQTT ブローカーのアドレス（`host:port`）。         |
| `username`         | string   | `""`            | リモートブローカー認証用のユーザー名。                       |
| `password`         | string   | `""`            | リモートブローカー認証用のパスワード。                       |
| `ssl.enable`       | boolean  | `false`         | リモートブローカー接続時の SSL/TLS を有効化。                |
| `ssl.verify`       | string   | `verify_none`   | TLS 検証モード。サポート値：`verify_none`、`verify_peer`。   |
| `ssl.sni`          | string   | サーバーホスト名 | TLS Server Name Indication。デフォルトはサーバーホスト名。`"disable"` で無効化可能。 |
| `ssl.cacertfile`   | string   | —               | リモートブローカー証明書検証用の CA 証明書ファイル。        |
| `ssl.certfile`     | string   | —               | 相互 TLS 認証用のクライアント証明書ファイル。                |
| `ssl.keyfile`      | string   | —               | 相互 TLS 認証用のクライアント秘密鍵ファイル。                |

#### キュー

| フィールド              | 型     | デフォルト                  | 説明                                                                                         |
|------------------------|--------|----------------------------|----------------------------------------------------------------------------------------------|
| `queue.base_dir`       | string | `"emqx_bridge_mqtt_dq"`    | ディスクキューのセグメントファイルのベースディレクトリ。ブリッジ名とパーティションインデックスが自動付加される（例：`<base_dir>/<bridge_name>/<index>`）。相対パスは EMQX の `data_dir` 基準で解決。絶対パスはそのまま使用。 |
| `queue_seg_bytes`      | string | `"100MB"`                  | キューセグメントファイルの最大サイズ。                                                        |
| `queue.max_total_bytes`| string | `"1GB"`                    | パーティションごとの最大ディスクキューサイズ。各ブリッジは `buffer_pool_size` 個のパーティションを使用するため、最大ディスク使用量は `buffer_pool_size` × この値。超過時は最古メッセージが破棄される。 |

## トピックテンプレート

`remote_topic` フィールドは `${topic}` プレースホルダーをサポートし、転送時に元のパブリッシュトピックに置換されます。

例：
- `remote_topic = "${topic}"` — 元のトピックを変更せず転送。
- `remote_topic = "forwarded/${topic}"` — プレフィックスを追加。
- `remote_topic = "region1/${topic}"` — リージョンのネームスペースを追加。

`remote_topic` はキューからメッセージを送信する際に適用されます。  
このフィールドを変更した場合、該当ブリッジを再起動後にキュー内のメッセージは新しいテンプレートを使用します。

## REST API

プラグインは EMQX プラグイン API ベースパス以下に4つのエンドポイントを公開します：

- `GET /api/v5/plugin_api/emqx_bridge_mqtt_dq/metrics` — Prometheus テキスト形式
- `GET /api/v5/plugin_api/emqx_bridge_mqtt_dq/stats` — JSON ダッシュボードスナップショット
- `GET /api/v5/plugin_api/emqx_bridge_mqtt_dq/stats/<bridge>` — 指定ブリッジのみ
- `GET /api/v5/plugin_api/emqx_bridge_mqtt_dq/status` — プラグイン／クラスターのヘルスサマリー

すべての JSON エンドポイントは `application/json; charset=utf-8` を返します。

JSON API はクラスタ集約済みです。ノードが利用不可またはタイムアウトした場合でもベストエフォートでデータを返しますが、レスポンスにクラスタの完全性メタデータが含まれます。

例：

```bash
curl -u admin:public \
  http://127.0.0.1:18083/api/v5/plugin_api/emqx_bridge_mqtt_dq/metrics
```

```bash
curl -u admin:public \
  http://127.0.0.1:18083/api/v5/plugin_api/emqx_bridge_mqtt_dq/stats
```

### `/stats` レスポンス構造

`/stats` のレスポンスボディには以下が含まれます：

- `cluster`：クラスタの完全性と失敗ノード情報
- `uptime_seconds`：応答したノードの中で最大のプラグイン稼働時間（秒）
- `summary`：全ブリッジの合計値
- `bridges`：設定された各ブリッジの情報

例：

```json
{
  "cluster": {
    "complete": true,
    "responded_nodes": ["emqx@127.0.0.1"],
    "failed_nodes": [],
    "timeout_ms": 5000
  },
  "uptime_seconds": 123,
  "summary": {
    "bridge_count": 1,
    "running_bridge_count": 1,
    "buffered": 12,
    "backlog": 3,
    "inflight": 8,
    "enqueue": 1000,
    "dequeue": 995,
    "publish": 990,
    "drop": 5
  },
  "bridges": [
    {
      "name": "to-cloud",
      "config_state": "enabled",
      "runtime_state": "running",
      "status": "ok",
      "status_reason": null,
      "enqueue": 1000,
      "dequeue": 995,
      "publish": 990,
      "drop": 5,
      "retried_by_reason": {
        "connect_failed": 2,
        "reason_code": 3
      },
      "buffered": 12,
      "backlog": 3,
      "inflight": 8,
      "buffers": [
        {
          "bridge": "to-cloud",
          "index": 0,
          "status": "running",
          "buffered": 12
        }
      ],
      "connectors": [
        {
          "bridge": "to-cloud",
          "index": 0,
          "status": "connected",
          "backlog": 3,
          "inflight": 8
        }
      ]
    }
  ]
}
```

`GET /stats/<bridge>` は以下を返します：

```json
{
  "cluster": {
    "complete": true,
    "responded_nodes": ["emqx@127.0.0.1"],
    "failed_nodes": [],
    "timeout_ms": 5000
  },
  "bridge": {
    "name": "to-cloud",
    "config_state": "enabled",
    "runtime_state": "running",
    "status": "ok"
  }
}
```

指定したブリッジが現在の設定に存在しない場合、API は `404` を返します。

`GET /status` は簡潔なヘルスビューを返します：

```json
{
  "plugin": "emqx_bridge_mqtt_dq",
  "cluster": {
    "complete": true,
    "responded_nodes": ["emqx@127.0.0.1"],
    "failed_nodes": [],
    "timeout_ms": 5000
  },
  "status": "ok",
  "bridge_count": 1
}
```

`/metrics` エンドポイントはクラスタ集約済みの Prometheus テキスト形式を返し、以下のようなメトリクスを含みます：

- `emqx_bridge_mqtt_dq_uptime_seconds`
- `emqx_bridge_mqtt_dq_bridge_enqueue_total{bridge="..."}`
- `emqx_bridge_mqtt_dq_bridge_dequeue_total{bridge="..."}`
- `emqx_bridge_mqtt_dq_bridge_publish_total{bridge="..."}`
- `emqx_bridge_mqtt_dq_bridge_drop_total{bridge="..."}`
- `emqx_bridge_mqtt_dq_bridge_status{bridge="...",status="..."}`
- `emqx_bridge_mqtt_dq_bridge_retry_reason_total{bridge="...",reason="..."}`
- `emqx_bridge_mqtt_dq_buffer_buffered{bridge="...",index="..."}`
- `emqx_bridge_mqtt_dq_connector_backlog{bridge="...",index="..."}`
- `emqx_bridge_mqtt_dq_connector_inflight{bridge="...",index="..."}`

### メトリクスの意味

#### ブリッジメトリクス

- `enqueue`：ローカルでブリッジのエンキュー経路に受け入れたメッセージ数
- `dequeue`：ローカルキューから永続的に取り出されたメッセージ数
- `publish`：リモートブローカーに正常にパブリッシュされたメッセージ数
- `drop`：キュー内で破棄されたメッセージ数
- `retried_by_reason`：リトライ理由別の試行回数
- `config_state`：設定上のブリッジの望ましい状態（`enabled` または `disabled`）
- `runtime_state`：実際のワーカー／ストレージ状態（`running`、`degraded`、`purged`）
- `status`：運用者向けのブリッジのヘルス状態（`ok`、`partial`、`disconnected`、`disabled`、`error`）

現在のリトライ理由は以下を含みます：

- `reason_code`：リモートブローカーが非成功の MQTT リーズンコードを返しリトライした
- `connect_failed`：接続またはパブリッシュ失敗によりリトライした
- `timeout`：タイムアウトによるリトライ分類
- `connection_lost`：関連クライアントプロセス終了によりインフライトメッセージをリトライ用に救出
- `other`：分類不能なリトライ理由のフォールバック

ブリッジが完全にドレインした後は以下が成立します：

- `enqueue = dequeue = publish + drop`

#### バッファメトリクス

- `buffered`：当該永続キューパーティションに格納されているメッセージ数
- バッファ行の `status`：ワーカーが存在する場合は `running`、それ以外は `missing`

このゲージは `replayq:open/1` 実行直後に更新されるため、新規トラフィック到着前でも永続化済みのメッセージが見えます。

#### コネクタメトリクス

- `backlog`：`emqtt` への送信待ちでコネクタのバックログキューに溜まっているメッセージ数
- `inflight`：すでに `emqtt` に渡され、完了待ちのメッセージ数
- コネクタ行の `status`：`connected`、`disconnected`、`partial`、`missing`、`unknown` のいずれか

## 設定変更時の挙動

設定更新はブリッジ単位で適用されます：

- 変更されたブリッジは再起動されます。
- 削除されたブリッジは停止します。
- 無効化されたブリッジは停止し、キューディレクトリをパージします。
- 新規ブリッジは起動します。
- 変更のないブリッジは継続稼働します。

プラグイン全体は設定更新ごとに再起動されません。  
ただし、再起動されたブリッジは短時間の引き継ぎウィンドウがあり、その間にマッチするメッセージが破棄される可能性があります。  
ブリッジに影響する変更はトラフィックが少ない時間帯に適用してください。

### 設定変更前の注意

1. 影響を受けるブリッジを特定する。  
2. トラフィックが少ない時間帯に適用する。  
3. ダッシュボードのステータスとログを監視し、再起動や再接続エラーを確認する。  
4. 重要なパイプラインでは変更後にエンドツーエンドの配信検証を行う。

### `queue.base_dir` の変更

有効なブリッジで `queue.base_dir` を変更すると、新しいディレクトリでブリッジが再起動します。  
実際のキューパスは `<base_dir>/<bridge_name>/<index>` です。  
古いディレクトリは自動で削除されず、オーファンドデータとして残ります。  
不要になった古いディレクトリは、ブリッジが新パスで稼働していることを確認後に手動で削除してください。

### `buffer_pool_size` の変更

`buffer_pool_size` はブリッジごとのディスクキューパーティション数を制御します。  
メッセージは `erlang:phash2(Topic, buffer_pool_size)` によってパーティションに割り当てられます。  

この値の変更には以下の重要な副作用があります：

1. **プール縮小**（例：8 → 4）：新サイズ以上のインデックスのパーティションは消費されなくなります。古いファイルは `queue.base_dir` 以下に残り、手動でクリーンアップが必要です。  
2. **プール拡大**（例：4 → 8）：ハッシュ空間が変わるため、以前はパーティション N に割り当てられていたトピックがパーティション M に移動する可能性があります。既存の古いパーティション内のメッセージは順序を保って配信されますが、新しいメッセージは別パーティションに入るため、移行期間中はトピック単位の順序が破綻します。  
3. **ブリッジ単位のドロップウィンドウ**：`buffer_pool_size` の変更はブリッジ再起動を伴い、その間にインフライトのマッチメッセージが破棄される可能性があります。

## メッセージ配信保証

このプラグインは通常動作下での **at-least-once** 配信を提供し、障害が継続する場合は **ベストエフォート** 配信となります。以下のシナリオでメッセージが失われる可能性があります。

### ディスクキューのオーバーフロー

キューパーティションが `queue.max_total_bytes` を超えると、そのパーティション内の最も古いメッセージが静かに破棄され、新しいデータのための領域が確保されます。  
警告ログ（`mqtt_dq_buffer_overflow`）が定期的に出力されます（メッセージ単位ではありません）。

**対策**：`queue.max_total_bytes` を増やす、`buffer_pool_size` を増やしてパーティション数を分散する、またはメッセージスループットを減らす。

### リモートブローカーによるパブリッシュ拒否

リモートブローカーが PUBACK（QoS 1）または PUBREC（QoS 2）で非成功の MQTT リーズンコードを返した場合、コネクタは最大3回までリトライします。  
すべてのリトライが失敗するとメッセージは破棄され、警告ログ（`mqtt_dq_publish_dropped`）が出力されます。

主な拒否理由コード：

| コード | 意味（MQTT 5.0）               |
|--------|-------------------------------|
| 16     | マッチするサブスクライバーなし |
| 128    | 未指定のエラー                |
| 131    | 実装固有のエラー             |
| 135    | 認可されていない             |
| 144    | トピック名が無効            |
| 145    | パケット識別子が使用中       |
| 151    | クォータ超過                |

注：コード 0（成功）と 16（マッチするサブスクライバーなし）は成功扱いでリトライされません。

**対策**：リモートブローカーの ACL やトピックポリシーを確認し、ログの理由コードを調査してください。

### 接続障害の繰り返し

リモートブローカーへの接続が切断されるたびに、未アックのメッセージはリトライ回数を1回消費します。  
3回の接続障害が成功配信なしに累積すると、そのメッセージは破棄されます。

例：ネットワーク障害中にパブリッシュされたメッセージ  
1. ローカルでキューイング（リトライカウンター=3）  
2. リモート再接続、メッセージ送信 — ACK 前に切断（リトライカウンター=2）  
3. 再接続、再送信 — 切断（リトライカウンター=1）  
4. 再接続、再送信 — 拒否または切断（リトライカウンター=0）  
5. メッセージ破棄、警告ログ出力

**対策**：リモートブローカーが繰り返し接続不能になる原因を調査してください。  
一時的なネットワーク障害は透過的に処理されますが、継続的な不安定性が問題です。

### エンキューのバックプレッシャー（QoS > 0 のローカルパブリッシュ）

QoS 1 または 2 のクライアントがブリッジにマッチするメッセージをパブリッシュすると、プラグインはバッファワーカーのメールボックスにメッセージを送信し、ディスク書き込み確認まで最大 `enqueue_timeout_ms`（デフォルト 5000 ms）までパブリッシュセッションをブロックします。

このタイムアウトが発生してもメッセージ自体は失われません。  
メッセージは既にバッファワーカーの Erlang メールボックスに存在し、最終的にディスクキューに書き込まれます。  
タイムアウトはローカルパブリッシュ経路のブロック時間を制御するだけです。

重要な理由：`message.publish` フックは MQTT セッションプロセス内で実行されます。  
フックがブロックしている間、セッションはそのクライアントからの他のメッセージを処理できません。  
バッファワーカーが遅い（例：ディスク I/O ストールやメールボックスのバックログ増大）場合、タイムアウトがなければ1つの遅いブリッジがクライアントセッションを無期限に停止させる可能性があります。

タイムアウト発生時の動作：

1. セッションプロセスは待機をやめて通常処理を継続。  
2. クライアントには通常通り PUBACK/PUBREC が返され、エラーは通知されない。  
3. 警告ログ（`mqtt_dq_enqueue_timeout`）を出力。  
4. メッセージはバッファワーカーのメールボックスに残り、ワーカーが追いついた時点でディスクキューに書き込まれる。

リスクは間接的です。バッファワーカーが継続的に遅延するとメールボックスが無制限に増加し、メモリ使用量が増大します。これはブリッジが受信メッセージレートに追いつけていない兆候です。

**対策**：`buffer_pool_size` を増やして負荷分散、`queue.base_dir` に高速ストレージを使用、またはマッチするトピックのメッセージレートを下げる。

注：QoS 0 のローカルパブリッシュは非同期でエンキューされ、パブリッシュセッションにバックプレッシャーはかかりません。

### ブリッジ再起動時のウィンドウ

設定変更、プラグインリロード、有効／無効切り替えによるブリッジ再起動時には、マッチするメッセージが捕捉されない短時間のウィンドウがあります。

**対策**：トラフィックが少ない時間帯に設定変更を適用してください。

### QoS 0 の TCP レベル配信

リモートブローカーへの QoS 0 パブリッシュは、メッセージがローカルの TCP 送信バッファに到達した時点で配信成功と見なされます。  
リモートブローカーが TCP スタックで受け入れた後にクラッシュし、ブローカーがメッセージを処理する前に停止した場合、メッセージは失われる可能性がありますが、コネクタにはエラーが通知されません。

これは MQTT QoS 0 の特性であり、本プラグイン固有の問題ではありません。

## 運用上の注意

### 永続化

バッファされたメッセージは以下の状況でも保持されます：

- EMQX ノードの再起動  
- プラグインのリロードおよびアップグレード  
- リモートブローカーへの一時的なネットワーク障害  

### キュー制限

キュー使用量がパーティションごとの `queue.max_total_bytes` を超えると、最古のメッセージが破棄されます。警告ログが出力されます。

### プールサイズ設定

各バッファワーカーは `BufferIndex rem pool_size` により正確に1つのコネクタに割り当てられます。負荷を均等に分散するには：

- `buffer_pool_size` は `pool_size` 以上に設定すること。  
- `buffer_pool_size` は `pool_size` の倍数であること（`buffer_pool_size mod pool_size = 0`）。

良い例：`pool_size = 4, buffer_pool_size = 4`（1:1）、`pool_size = 4, buffer_pool_size = 8`（2:1）。  
悪い例：`pool_size = 4, buffer_pool_size = 5` — コネクタ0が2つのバッファを担当し、他は1つでスループットが不均一になる。

コネクタが切断されると、割り当てられたバッファワーカーは一時停止し、再接続後に自動で再開します。

### 順序性

安定したブリッジ設定下ではトピック単位の順序性は維持されます。  
`buffer_pool_size` を変更すると、前述の通り一時的に順序が乱れる可能性があります。

### パブリッシャーのアック挙動（QoS 1/2）

ブリッジにマッチするメッセージについて：

- クライアントへの `PUBACK`（QoS 1）および `PUBREC`（QoS 2）は、EMQX がディスクキューへのエンキュー確認（`enqueue_timeout_ms`）を待つ間、遅延する可能性があります。  
- エンキュー待機がタイムアウトしても、EMQX はクライアントのパブリッシュフローを完了します。  
- クライアントはディスクキューのエンキュータイムアウトによるパブリッシュエラーを受け取りません。

<!-- PLUGIN-DOWNLOADS:BEGIN (auto-generated, do not edit) -->

## ダウンロード

各 EMQX リリース向けの tarball：

| EMQX バージョン | プラグインバージョン | パッケージ |
|---|---|---|
| 6.1.2 | 0.5.2 | [emqx_bridge_mqtt_dq-0.5.2.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.1.2/emqx_bridge_mqtt_dq-0.5.2.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.1.2/emqx_bridge_mqtt_dq-0.5.2.sha256)) |
| 6.1.3 | 0.5.2 | [emqx_bridge_mqtt_dq-0.5.2.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.1.3/emqx_bridge_mqtt_dq-0.5.2.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.1.3/emqx_bridge_mqtt_dq-0.5.2.sha256)) |
| 6.1.4 | 0.5.2 | [emqx_bridge_mqtt_dq-0.5.2.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.1.4/emqx_bridge_mqtt_dq-0.5.2.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.1.4/emqx_bridge_mqtt_dq-0.5.2.sha256)) |
| 6.1.5 | 0.5.2 | [emqx_bridge_mqtt_dq-0.5.2.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.1.5/emqx_bridge_mqtt_dq-0.5.2.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.1.5/emqx_bridge_mqtt_dq-0.5.2.sha256)) |
| 6.1.6 | 0.5.2 | [emqx_bridge_mqtt_dq-0.5.2.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.1.6/emqx_bridge_mqtt_dq-0.5.2.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.1.6/emqx_bridge_mqtt_dq-0.5.2.sha256)) |

<!-- PLUGIN-DOWNLOADS:END -->
