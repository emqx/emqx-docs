# EMQX Backup Sync

このプラグインは、既存のデータバックアップAPIを使用して、プライマリEMQXクラスターからセカンダリEMQXクラスターへ選択されたバックアップデータを定期的に同期します。

セカンダリクラスターはプライマリクラスターに対してバックアップファイルのエクスポートを呼び出し、そのファイルをダウンロードしてローカルにアップロードし、インポートします。選択された設定ルートはEMQXの既存の設定インポートのセマンティクスに従ってインポートされます。選択されたMnesiaテーブルセットはスナップショットとしてインポートされるため、セカンダリクラスターにのみ存在するレコードは削除されます。選択されていないルートやテーブルセットは変更されません。

## 設定

各セカンダリクラスターにプラグインをインストールして起動してください。プライマリクラスターにはこのプラグインをインストールする必要はなく、セカンダリクラスターからアクセス可能なダッシュボードのデータバックアップAPIがあれば十分です。

```hocon
primary {
  base_url = "https://primary.example.com:18083/api/v5"
  api_key = "sync-key"
  api_secret = "sync-secret"
  ssl {
    enable = true
    server_name_indication = "primary.example.com"
    verify = "verify_peer"
    cacertfile = "/etc/emqx/certs/primary-ca.pem"
    certfile = ""
    keyfile = ""
  }
}

sync {
  interval = "5m"
  root_keys = [
    "connectors",
    "actions",
    "sources",
    "rule_engine",
    "listeners",
    "schema_registry"
  ]
  table_sets = [
    "banned",
    "builtin_authn",
    "builtin_authz"
  ]
  timeout = "30s"
  retain_remote_backup = false
  retain_backup_after_import = true
}
```

設定されたAPIキーはプライマリクラスターのデータバックアップエンドポイントにアクセス可能でなければなりません。`primary.api_key`および`primary.api_secret`は直接設定するか、`file://`パス（例：`file:///etc/emqx/backup-sync-api-key`）として指定できます。

サポートされる`sync.root_keys`の値は、`connectors`、`actions`、`sources`、`rule_engine`、`listeners`、`schema_registry`、`authentication`、および`authorization`です。

ルールは一般的にコネクター、アクション、ソース、およびスキーマレジストリのオブジェクトに依存します。`rule_engine`を依存関係なしに同期すると、インポートに失敗したり不完全なランタイム動作を引き起こす可能性があります。これらの依存するルートは、セカンダリクラスターに既に存在しない限り、`sync.root_keys`に含めてください。

デフォルトでは、同期には`banned`、`builtin_authn`、および`builtin_authz`のテーブルセットも含まれます。これらの選択されたテーブルセットはセカンダリクラスター上で置き換えられます。設定のみの同期が必要な場合は、`sync.table_sets = []`に設定してください。サポートされる`sync.table_sets`の値は、`banned`、`builtin_authn`、`builtin_authz`、`builtin_retainer`、`psk`、および`mt`です。プライマリのデータバックアップAPIは、APIキーで呼び出した場合、`dashboard_users`や`api_keys`を含みません。

## CLI

セカンダリノード上で以下のコマンドを使用してローカルの同期ワーカーを確認できます。

```bash
emqx ctl backup_sync status
```

このコマンドは、ローカルノード、ヘルス状態、ワーカー状態、選択されたコアノード、次回のスケジュールされた同期、および機密情報を除いた同期設定を表示します。

<!-- PLUGIN-DOWNLOADS:BEGIN (auto-generated, do not edit) -->

## ダウンロード

各EMQXリリース用のtarball：

| EMQXバージョン | プラグインバージョン | パッケージ |
|---|---|---|
| 6.3.0 | 0.1.3 | [emqx_backup_sync-0.1.3.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.0/emqx_backup_sync-0.1.3.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.0/emqx_backup_sync-0.1.3.sha256)) |
| 6.3.1 | 0.1.3 | [emqx_backup_sync-0.1.3.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.1/emqx_backup_sync-0.1.3.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.1/emqx_backup_sync-0.1.3.sha256)) |
| 6.3.2 | 0.1.3 | [emqx_backup_sync-0.1.3.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.2/emqx_backup_sync-0.1.3.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.2/emqx_backup_sync-0.1.3.sha256)) |
| 6.3.3 | 0.1.4 | [emqx_backup_sync-0.1.4.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.3/emqx_backup_sync-0.1.4.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.3/emqx_backup_sync-0.1.4.sha256)) |
| 6.3.4 | 0.1.4 | [emqx_backup_sync-0.1.4.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_backup_sync-0.1.4.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.3.4/emqx_backup_sync-0.1.4.sha256)) |

<!-- PLUGIN-DOWNLOADS:END -->
