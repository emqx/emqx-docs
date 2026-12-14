# Hot Upgrade (Relup)

このプラグインは、実行中のEMQXノードに対して `.relup` 形式のコード変更指示を適用することで、VMを再起動せずにパッチリリースを展開できるようにします。

オペレーターは各ノードで `emqx ctl relup ...` CLIを使って操作します。クラスター全体への展開はオペレーターの責任であり、オーケストレーション機能は組み込まれていません。

## 使用タイミング

ホットアップグレードは以下の場合に適しています：

- 適用したいホップが `emqx ctl relup list-supported-paths` でリストされている（宣言された `{from, target}` ホップのみサポート）。
- 次のノードに進む前にターゲットノードを検証できる。
- `data/` のバックアップを保持している。適用済みホップのインプレースロールバックはありません（[ロールバック](#rollback)参照）。

これらを満たせない場合は、通常のローリング再起動を行ってください。

## オペレーターのワークフロー

### 1. プラグインのインストール

以下の[ダウンロード](#download)セクションからEMQXバージョンに合ったtarballを取得し、ダッシュボード（またはREST API / CLI）から他のプラグインと同様にインストールします。

### 2. アップグレードパスのサポート確認

```bash
emqx ctl relup list-supported-paths
```

出力には、このプラグインバージョンの `priv/relup/` にバンドルされている `{from, target}` ホップが表示されます。ホップが見つからない場合、そのパスのホットアップグレードは利用できません。通常の再起動ベースのアップグレードに切り替えてください。

### 3. 各ノードにターゲットリリースを配置

各ノードで、EMQXプロセスが読み取れるパスに以下の2ファイルをコピーします：

- `emqx-enterprise-<TargetVsn>-<os>-<arch>.tar.gz`：EMQXターゲットリリースのtarball
- `<tarball>.sha256`：sha256ダイジェスト。標準の `sha256sum` 形式（`<digest>  <filename>`）が受け入れられます。

### 4. アップグレードのトリガー

各ノードで以下を実行します：

```bash
emqx ctl relup upgrade <TarballPath> [--force]
```

このハンドラーは以下を行います：

- `<TarballPath>.sha256` と実際のダイジェストを照合し、不一致の場合は展開を拒否。
- `data/patches/` に `*.beam` ファイルがある場合は続行を拒否。このディレクトリは `vm.args -pa` でコードパスの先頭に追加されるため、アップグレードターゲットのモジュールより優先されます。ターゲットリリースにホットパッチ済みの修正が含まれている場合、古いbeamファイルが読み込まれる恐れがあります。パッチファイルを削除するか、ターゲットリリース上に適用し続けたい場合のみ `--force` を使用してください。
- tarballを展開し、`releases/emqx_vars` から `REL_VSN` を読み込みます。
- `priv/relup/*.relup` の中から一致する `{from, target}` ホップを探し、宣言されたコード変更指示とポストアップグレードコールバックを実行します。

### 5. ノードの検証

次の項目を確認してから次に進みます：

- `emqx ctl status` がノードが稼働中であることを報告する。
- `<RootDir>/relup/current` がターゲットバージョンと一致し、`<RootDir>/relup/<TargetVsn>/` に `bin/`、`erts-*/`、`lib/`、`releases/` が存在する。

次回の `emqx start` / `restart` で、`bin/emqx` ラッパーは `relup/current` を検出し、展開済みのツリー（新しいERTS、新しいbinスクリプト、新しいlib）にexecします。元の `<RootDir>` は `data/`、`etc/`、`log/`、`plugins/` の管理権限を保持します。

### 6. 成功後のクリーンアップ

クラスター全体がターゲットバージョンに移行したら、手動で配置したtarballとその `.sha256` サイドカーを削除してください。プラグインはソースパスを追跡しないため、プラグイン側にクリーンアップすべき状態はありません。

## アップグレード履歴

各ノードは `emqx_relup_log` テーブル（ディスクバック、ローカルコンテンツ）に独自の監査ログを保持します。この履歴はプラグインアンインストール後も残り、再インストールで再接続されて行が維持されます。

CLIで確認またはクリア可能です：

```bash
emqx ctl relup logs           # 最近のアップグレード試行を表示
emqx ctl relup logs-clear     # このノードのログ行をすべて削除
```

## ロールバック

適用済みホップのインプレースロールバックはありません。ホットアップグレードはライブVMに対して `code_changes` を実行し、`post_upgrade_callbacks` がディスク上のデータを変更している可能性があるため、これを元に戻すことはプラグインではサポートしていません。

実用的なフォールバック方法：

- **次の再起動前に**、アップグレードは成功したが新しいコードが不具合を起こし、ディスク上のデータが旧リリースと互換性がある場合：

  ```bash
  rm <RootDir>/relup/current
  # 必要に応じて: rm -rf <RootDir>/relup/<TargetVsn>/
  emqx restart
  ```

  ラッパーは元の `<RootDir>/bin/emqx` ツリーにフォールバックします。これは起動パスのみを回復し、不具合アップグレード時のVM内のライブ状態は既に失われています。

- **それ以外の場合**、アップグレード前にバックアップした `data/`（mnesia、設定など）から復元し、旧EMQXリリースを再インストールしてください。この点を考慮してアップグレードウィンドウを計画してください。

## ホップの作成（開発者向けメモ）

新しいホップを追加するには、必要な各リリースについて：

1. `priv/relup/<from>-to-<to>.relup` にホップの `code_changes` と `post_upgrade_callbacks` を宣言します。プラグインソースの `priv/relup/README.md` にスキーマ、サポートされる命令、ポストアップグレードコールバックの仕様があります。特に、新しいEMQXの `emqx_post_upgrade` に `pr_NNNNN_*` コールバックを追加する場合、relupホップはコールバック呼び出し前にそのモジュールをリロードするか、このプラグインに `emqx_post_upgrade_<TargetVsn>.erl` としてコールバックを同梱する必要があります。
2. このプラグインの `VERSION` を上げて再公開します。

プラグインはアプリ起動時にすべての `priv/relup/*.relup` を検証し、不正なエントリは警告ログを出してスキップします。致命的エラーにはなりません。

<!-- PLUGIN-DOWNLOADS:BEGIN (auto-generated, do not edit) -->

## Download

各EMQXリリースのtarball：

| EMQX Version | Plugin Version | Package |
|---|---|---|
| 6.1.2 | 1.0.0 | [emqx_relup-1.0.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.1.2/emqx_relup-1.0.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.1.2/emqx_relup-1.0.0.sha256)) |
| 6.1.3 | 1.0.0 | [emqx_relup-1.0.0.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.1.3/emqx_relup-1.0.0.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.1.3/emqx_relup-1.0.0.sha256)) |
| 6.1.4 | 1.0.1 | [emqx_relup-1.0.1.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.1.4/emqx_relup-1.0.1.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.1.4/emqx_relup-1.0.1.sha256)) |
| 6.1.5 | 1.0.2 | [emqx_relup-1.0.2.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.1.5/emqx_relup-1.0.2.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.1.5/emqx_relup-1.0.2.sha256)) |
| 6.1.6 | 1.0.2 | [emqx_relup-1.0.2.tar.gz](https://www.emqx.com/downloads/emqx-plugins/6.1.6/emqx_relup-1.0.2.tar.gz) ([sha256](https://www.emqx.com/downloads/emqx-plugins/6.1.6/emqx_relup-1.0.2.sha256)) |

<!-- PLUGIN-DOWNLOADS:END -->
