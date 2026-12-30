# インストールとマイグレーション

本章では、EMQXの基本的なインストール手順、最小ハードウェア仕様、将来の設定およびメンテナンス作業を容易にするためのファイルおよびディレクトリの場所について説明します。また、EMQX Enterpriseのライセンス設定方法とEMQX 4.4からEMQX 5.1へのマイグレーション方法についても解説します。

## サポートされているオペレーティングシステム

以下の表は、EMQXがサポートするオペレーティングシステムとバージョンを示しています。

| オペレーティングシステム           | サポートされているバージョン                  | x86_64/amd64 | arm64 |
| :--------------------------------- | :-------------------------------------------- | :----------- | :---- |
| [Ubuntu](./install-ubuntu.md)      | Ubuntu 22.04<br />Ubuntu 24.04<br />Ubuntu 26.04 | 対応          | 対応   |
| [Debian](./install-debian.md)      | Debian 11<br />Debian 12<br />Debian 13       | 対応          | 対応   |
| [CentOS/RHEL](./install-rhel.md)   | Rocky Linux 8<br />Rocky Linux 9<br />Rocky Linux 10 | 対応          | 対応   |
| [Amazon Linux](./install-rhel.md)  | Amazon Linux 2023                             | 対応          | 対応   |
| [macOS](./install-macOS.md)        | macOS 15<br />macOS 26                        | 非対応        | 対応   |

<!-- ## ハードウェア仕様

クライアント接続数、メッセージレート、メッセージサイズ、および有効化されている機能に応じて、EMQXの最小ハードウェア仕様は異なります。

以下は、単純なワークロードでEMQXを実行し、100,000クライアント接続および毎秒100,000メッセージのスループットをサポートするためのハードウェア仕様です。

| 項目           | 最小構成             | 推奨構成                 |
| -------------- | -------------------- | ------------------------ |
| **ノード**     | 1                    | 2                        |
| **CPU**        | 1コア                | 16コア                   |
| **メモリ**     | 512MB                | 32GB                     |
| **ディスク容量** | 1GB                  | 50GB                     |

::: tip

本番環境では、[Server Estimate](https://www.emqx.com/en/server-estimate) 計算ツールを使用して、最大接続数やメッセージスループットに応じた推奨ハードウェア仕様を計算できます。

::: -->

## インストール環境

EMQXを動作させるErlang VMは、[ファイル名](https://www.erlang.org/doc/apps/stdlib/unicode_usage.html#unicode-filenames)やインタラクティブなErlangシェルでの[端末IO](https://www.erlang.org/doc/apps/stdlib/unicode_usage.html#the-interactive-shell)など、さまざまな機能でUnicodeをサポートするためにシステムのロケール設定に依存しています。

Linux OSを使用する場合は、EMQXを起動する前にシステム環境でUTF-8ロケールが有効になっていることを確認することを推奨します。以下のタブをクリックすると、各プラットフォームでUTF-8ロケールを有効にする方法が表示されます。

:::: tabs

::: tab Amazon Linux

[`cloud-init`](https://docs.aws.amazon.com/linux/al2023/ug/cloud-init.html)の設定でUTF-8ロケールを有効にします。

```bash
cat <<EOF | sudo tee /etc/cloud/cloud.cfg.d/99_locale.cfg
#cloud-config
locale: C.utf8
EOF
```

:::

::: tab CentOS

通常、systemd環境下で`localectl`により有効化されます。

```bash
sudo localectl set-locale LANG=C.UTF-8
```

:::

::: tab Debian

UTF-8ロケールは以下の2つの方法で有効化できます。

- systemd環境下で[`localectl`](https://www.freedesktop.org/software/systemd/man/latest/localectl.html)を使用する方法：

  ```bash
  sudo localectl set-locale LANG=C.UTF-8
  ```

- それ以外の場合は[`update-locale`](https://manpages.debian.org/buster/locales/update-locale.8.en.html)を使用します。

  ```bash
  sudo update-locale LANG=C.UTF-8
  ```

:::

::: tab Ubuntu

`update-locale`コマンドでUTF-8ロケールを有効にします。

```bash
sudo update-locale LANG=C.UTF-8
```

:::

::::

## ポート使用状況

EMQXはデフォルトで以下のポートを使用します。これらのポートが他のアプリケーションで使用されていないことを確認し、必要に応じてファイアウォールを開放してEMQXが正常に動作するようにしてください。

| ポート  | プロトコル | 説明                                                        |
| ------- | ---------- | ----------------------------------------------------------- |
| 1883    | TCP        | TCP上のMQTTリスナーポート。主に暗号化されていないMQTT接続に使用されます。 |
| 8883    | TCP        | SSL/TLSによるMQTTリスナーポート。暗号化されたMQTT接続に使用されます。 |
| 8083    | TCP        | WebSocket上のMQTTリスナーポート。WebSocket経由のMQTT通信に使用されます。 |
| 8084    | TCP        | WSS（SSL上のWebSocket）リスナーポート。暗号化されたWebSocket接続に使用されます。 |
| 18083   | HTTP       | EMQXダッシュボードおよびREST APIの管理コンソールおよびAPIインターフェース用ポート。 |
| 4370    | TCP        | Erlang分散ポート。実際のポートはノード名に応じて`BasePort (4370) + Offset`となります。 |
| 5370    | TCP        | クラスターRPCポート（Docker環境では5369）。実際のポートはノード名に応じて`BasePort (5370) + Offset`となります。 |

::: tip 注意

クラスターを形成していなくても、EMQXはポート4370および5370でリスニングします。これらのポートは固定で変更できません。Offsetはノード名のName部分（`Name@Host`）の数値サフィックスによって決まります。数値サフィックスがない場合はデフォルトで0です。詳細は[ポートマッピング](../../guides/cluster/security.md#port-mapping)を参照してください。

:::

## ファイルとディレクトリ

インストール後、EMQXは実行ファイルや設定ファイル、データ、ログを格納するためのいくつかのディレクトリを作成します。以下の表は、作成されるディレクトリとインストール方法ごとのファイルパスを示しています。

| ディレクトリ | 説明               | tar.gzでインストール | RPM/DEBでインストール   |
| ------------ | ------------------ | -------------------- | ----------------------- |
| `etc`        | 静的設定ファイル    | `./etc`              | `/etc/emqx`             |
| `data`       | データベースおよび設定 | `./data`             | `/var/lib/emqx`         |
| `log`        | ログファイル        | `./log`              | `/var/log/emqx`         |
| `releases`   | 起動指示ファイル    | `./releases`         | `/usr/lib/emqx/releases`|
| `bin`        | 実行ファイル        | `./bin`              | `/usr/lib/emqx/bin`     |
| `lib`        | Erlangコード       | `./lib`              | `/usr/lib/emqx/lib`     |
| `erts-*`     | Erlangランタイム   | `./erts-*`           | `/usr/lib/emqx/erts-*`  |
| `plugins`    | プラグイン          | `./plugins`          | `/usr/lib/emqx/plugins` |

EMQX 6.3.0以降、RPMおよびDEBパッケージは上記のFilesystem Hierarchy Standardパスへのシンボリックリンクを持つ`/opt/emqx`を作成します。これにより、オペレーターやスクリプトはDockerイメージと同じ`/opt/emqx/...`パスを使用できます。

| シンボリックリンク      | ターゲットパス             |
| ----------------------- | -------------------------- |
| `/opt/emqx/bin`         | `/usr/lib/emqx/bin`        |
| `/opt/emqx/data`        | `/var/lib/emqx`            |
| `/opt/emqx/etc`         | `/etc/emqx`                |
| `/opt/emqx/lib`         | `/usr/lib/emqx/lib`        |
| `/opt/emqx/log`         | `/var/log/emqx`            |
| `/opt/emqx/plugins`     | `/usr/lib/emqx/plugins`    |
| `/opt/emqx/releases`    | `/usr/lib/emqx/releases`   |
| `/opt/emqx/erts-*`      | `/usr/lib/emqx/erts-*`     |

パッケージのインストールまたはアップグレード時にこれらのシンボリックリンクが作成または更新されます。アンインストール時には、`/opt/emqx`が空の場合のみ削除されます。`/opt/emqx`直下に直接追加されたその他のコンテンツは保持されます。

シンボリックリンクは常に上記のターゲットを指します。カスタムのデータ、ログ、プラグインディレクトリを設定しても対応するシンボリックリンクは更新されません。

::: tip

1. 圧縮パッケージでインストールした場合、ディレクトリはソフトウェアをインストールしたディレクトリに対する相対パスです。  
2. Dockerコンテナでインストールした場合、EMQXは`/opt/emqx`ディレクトリにインストールされます。  
3. `data`、`log`、`plugins`ディレクトリは設定ファイルで変更可能です。パフォーマンス向上のため、`data`ディレクトリは高速ディスクにマウントすることを推奨します。同一クラスターに属するノードは`data`ディレクトリの設定を統一してください。クラスターの詳細は[クラスター](../../develop/cluster/introduction.md)を参照してください。  
   :::

以下の表は、一部ディレクトリのファイルやサブフォルダの説明です。

| ディレクトリ | 説明                 | 権限   | ファイル                                                       |
| ------------ | -------------------- | ------ | -------------------------------------------------------------- |
| bin          | 実行ファイル          | 読み取り | `emqx`および`emqx.cmd`：EMQXの実行ファイル。詳細は[コマンドラインインターフェース](../../guides/cli.md)を参照してください。 |
| etc          | 設定ファイル          | 読み取り | `base.hocon`：ランタイムの設定変更で上書き可能なベース設定。<br /><br />`emqx.conf`：上書き不可の静的設定。<br /><br />`emqx-example-en.conf`：EMQXのデモ設定ファイルで、すべての設定項目を含みます。<br /><br />`acl.conf`：デフォルトのACLルール。<br /><br />`vm.args`：Erlang仮想マシンの動作パラメータ。<br /><br />`certs/`：EMQXのSSLリスナー用X.509鍵および証明書ファイル。外部システムとのSSL/TLS接続にも使用される場合があります。 |
| data         | 動作データ            | 書き込み | `authz`：REST APIまたはダッシュボードからアップロードされたファイル認可ルールを格納。詳細は[認可 - ファイル](../../guides/access-control/authz/file.md)を参照。<br /><br />`certs`：REST APIまたはダッシュボードからアップロードされた証明書ファイルを格納。<br /><br />`configs`：起動時に生成された設定ファイルやAPI・CLIからの設定上書きを格納。<br /><br />`mnesia`：EMQXの動作データを格納する組み込みデータベース。アラーム記録、クライアントの認証・認可情報、ダッシュボードユーザー情報などを含みます。**このディレクトリを削除すると、これらの動作データはすべて失われます。**<br /><br />  —  ノードごとのサブディレクトリ（例：`emqx@127.0.0.1`）を含む場合があります。ノード名変更時は対応するサブディレクトリも削除または移動してください。<br /><br />  —  組み込みデータベースのクエリには`emqx ctl mnesia`コマンドを使用します。詳細は[管理コマンドCLI](https://docs.emqx.com/en/enterprise/v5.0/admin/cli.html)を参照。<br /><br />`patches`：EMQXがホットパッチとして読み込む`.beam`ファイルを格納。迅速な修正に利用可能。<br /><br />`trace`：オンライントレースログファイル。<br /><br />本番環境では、データ安全のため`data`ディレクトリ（`trace`フォルダを除く）を定期的にバックアップすることを推奨します。 |
| log          | 動作ログ              | 読み取り | `emqx.log.*`：EMQXの動作ログ。詳細は[ログ](../../guides/observability/log.md)を参照してください。 |

:::tip

EMQXは設定情報を`data/configs`および`etc`ディレクトリに保存します。`etc`ディレクトリは読み取り専用の設定ファイルを格納し、ダッシュボードやREST APIからの設定更新は`data/configs`に保存され、ランタイムでのホットリロードをサポートします。

- `etc/base.hocon`：ランタイム設定変更で上書き可能なベース設定。  
- `etc/emqx.conf`：上書き不可の静的設定。  
- `data/configs/cluster.hocon`：ランタイム設定の上書きファイル。  

EMQXはこれらのファイルから設定項目を読み込み、Erlangネイティブの設定ファイル形式に変換してランタイムに適用します。
