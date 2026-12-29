# UbuntuへのEMQXインストール

このページでは、UbuntuシステムへのEMQXのインストールおよび起動方法について説明します。

対応バージョン：

- Ubuntu 26.04（EMQX 6.3.4以降）
- Ubuntu 24.04
- Ubuntu 22.04

::: tip
EMQX 6.3.0以降、Apt経由またはDEBパッケージからのEMQXインストールは、Dockerイメージと同じ`/opt/emqx/...`パスを提供します。パスの対応については[ファイルとディレクトリ](./install.md#files-and-directories)を参照してください。
:::

## Aptパッケージマネージャーによるインストール

EMQXのAptリポジトリはUbuntu 26.04用パッケージを提供していません。Ubuntu 26.04の場合は、[EMQX Enterpriseダウンロードサイト](https://www.emqx.com/en/downloads-and-install/enterprise?os=Ubuntu)からパッケージをダウンロードし、[手動パッケージインストール](#manual-package-installation)の手順に従ってください。

EMQXは、Aptパッケージマネージャーを利用したインストールをサポートしており、ユーザーに便利で信頼性の高いEMQXのインストールおよび更新管理方法を提供します。AptでのEMQXインストール手順は以下の通りです。

1. EMQXのAptリポジトリをインストールします：

   ```bash
   curl -s https://packagecloud.io/install/repositories/emqx/emqx-enterprise5/script.deb.sh | sudo bash
   ```

2. EMQXをインストールします：

   ```bash
   sudo apt-get install emqx-enterprise
   ```

3. EMQXを起動します：

   ```bash
   sudo systemctl start emqx
   ```

<a id="manual-package-installation"></a>

## 手動パッケージインストール

EMQXはdebパッケージまたはtar.gzパッケージによるインストールをサポートしています。他の対応システムでのインストールや別バージョンの試用については、[EMQX Enterpriseダウンロードサイト](https://www.emqx.com/en/downloads-and-install/enterprise)をご覧ください。

### debパッケージによるインストール

1. 公式ダウンロードページの[**Ubuntuタブ**](https://www.emqx.com/en/downloads-and-install/enterprise?os=Ubuntu)にアクセスします。
2. インストールしたいEMQXのバージョンを選択します。**パッケージタイプ**のドロップダウンから、UbuntuのバージョンとCPUアーキテクチャに合った`deb`パッケージを選択してください。
3. 下のリンクをクリックしてダウンロードします。コマンドラインでのダウンロードおよびインストール手順も参照可能です。

#### EMQXの起動

EMQXをsystemdサービスとして起動します。

```bash
sudo systemctl start emqx
```

::: tip
EMQX 6.3.0以降、`EMQX_SECURITY_PROFILE`などの起動時環境変数は`/etc/emqx/emqx.env`に設定してください。`emqx`コマンドはサービス起動、フォアグラウンド起動、`emqx ctl`のいずれの場合もこのファイルを読み込みます。パッケージアップグレード時もこのファイルの変更は保持されます。起動時環境変数の変更を反映させるにはEMQXノードの再起動が必要です。詳細は[起動時環境変数](../../guides/configuration/configuration.md#boot-time-environment-variables)を参照してください。
:::

#### EMQXのアンインストール

EMQXをアンインストールするには、以下のコマンドを実行してください。

```
sudo apt remove --purge emqx-enterprise
```

### tar.gzパッケージによるインストール

1. 公式ダウンロードページの[**Ubuntuタブ**](https://www.emqx.com/en/downloads-and-install/enterprise?os=Ubuntu)にアクセスします。
2. インストールしたいEMQXのバージョンを選択します。**パッケージタイプ**のドロップダウンから、UbuntuのバージョンとCPUアーキテクチャに合った`tar.gz`パッケージを選択してください。
3. 下のリンクをクリックしてダウンロードします。コマンドラインでのダウンロードおよびインストール手順も参照可能です。

#### EMQXの起動

インストール後、以下のコマンドでEMQXを起動します。

```bash
./emqx/bin/emqx foreground
```
