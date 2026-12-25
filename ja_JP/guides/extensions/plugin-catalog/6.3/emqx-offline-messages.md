# オフラインメッセージ

このプラグインは、サブスクライバーがオンラインでない場合に選択されたQoS 1/2のメッセージをパーシステンスし、後でマッチするサブスクライバーがオンラインになった際にそれらを再生します。

対応バックエンド：

- MySQL
- Redis

## 設定

プラグインは標準のEMQXプラグイン設定APIを通じて設定します：

`PUT /api/v5/plugins/<name-vsn>/config`

スキーマは`priv/config.hocon`に定義されており、RedisおよびMySQL用のバックエンド固有の設定が含まれています。

プラグインがメッセージをパーシステンスするのは以下の場合のみです：

- パブリッシュのQoSが`0`より大きい場合
- トピックが設定された`message.topic_filter`のいずれかにマッチする場合

## ビルドとテスト

リポジトリのルートからプラグインをビルドします：

```bash
make
```

このプラグインのCommon Testスイートを実行します：

```bash
make plugins/emqx_offline_messages-ct
```

## データベーススキーマ

### MySQL

```sql
CREATE TABLE IF NOT EXISTS `mqtt_msg` (
  `id` bigint unsigned NOT NULL AUTO_INCREMENT,
  `msgid` varchar(64) DEFAULT NULL,
  `topic` varchar(180) NOT NULL,
  `sender` varchar(64) DEFAULT NULL,
  `qos` tinyint(1) NOT NULL DEFAULT '0',
  `retain` tinyint(1) DEFAULT NULL,
  `payload` blob,
  `arrived` datetime NOT NULL,
  PRIMARY KEY (`id`),
  INDEX topic_index(`topic`)
)
ENGINE=InnoDB DEFAULT CHARSET=utf8MB4;
```

```sql
CREATE TABLE IF NOT EXISTS `mqtt_sub` (
  `clientid` varchar(64) NOT NULL,
  `topic` varchar(180) NOT NULL,
  `qos` tinyint(1) NOT NULL DEFAULT '0',
  PRIMARY KEY (`clientid`, `topic`)
)
ENGINE=InnoDB DEFAULT CHARSET=utf8MB4;
```

### Redis

Redisは`mqtt:sub:*`および`mqtt:msg:*`キー空間の下でハッシュとソート済みセットを使用します。

- サブスクリプション状態はクライアントIDをキーとするハッシュに格納されます。
- メッセージのペイロードはメッセージIDをキーとするハッシュに格納されます。
- トピックのインデックスはトピックをキーとするソート済みセットに格納されます。

<!-- PLUGIN-DOWNLOADS:BEGIN (auto-generated, do not edit) -->

## ダウンロード

各EMQXリリース用のtarball：

| EMQXバージョン | プラグインバージョン | パッケージ |
|---|---|---|
| 6.3.0 | 2.0.1 | [emqx_offline_messages-2.0.1.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.0/emqx_offline_messages-2.0.1.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.0/emqx_offline_messages-2.0.1.sha256)) |
| 6.3.1 | 2.0.1 | [emqx_offline_messages-2.0.1.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.1/emqx_offline_messages-2.0.1.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.1/emqx_offline_messages-2.0.1.sha256)) |
| 6.3.2 | 2.0.1 | [emqx_offline_messages-2.0.1.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.2/emqx_offline_messages-2.0.1.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.2/emqx_offline_messages-2.0.1.sha256)) |
| 6.3.3 | 2.0.2 | [emqx_offline_messages-2.0.2.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.3/emqx_offline_messages-2.0.2.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.3/emqx_offline_messages-2.0.2.sha256)) |
| 6.3.4 | 2.0.3 | [emqx_offline_messages-2.0.3.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_offline_messages-2.0.3.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_offline_messages-2.0.3.sha256)) |

<!-- PLUGIN-DOWNLOADS:END -->
