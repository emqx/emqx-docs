# UbuntuへのEMQXインストール

このページでは、UbuntuシステムにEMQXをインストールし起動する方法を案内します。

対応バージョン：

- Ubuntu 26.04
- Ubuntu 24.04
- Ubuntu 22.04

::: tip
EMQX 6.3.0以降、AptまたはDEBパッケージからのEMQXインストールは、Dockerイメージと同じ`/opt/emqx/...`パスを提供します。パスの対応については[ファイルとディレクトリ](./install.md#files-and-directories)をご参照ください。
:::

## Aptパッケージマネージャーによるインストール

EMQXのAptリポジトリはUbuntu 26.04用のパッケージを提供していません。Ubuntu 26.04の場合は、[EMQX Enterpriseダウンロードサイト](https://www.emqx.com/en/downloads-and-install/enterprise?os=Ubuntu)からパッケージをダウンロードし、[手動パッケージインストール](#manual-package-installation)の手順に従ってください。

EMQXはAptパッケージマネージャーによるインストールをサポートしており、ユーザーに便利で信頼性の高いEMQXのインストールおよび更新管理方法を提供します。Aptでのインストール手順は以下の通りです：

1. EMQXのaptリポジトリをインストールします：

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

## 手動パッケージインストール

EMQXはdebパッケージまたはtar.gzパッケージによるインストールをサポートしています。他の対応システムでのインストールや他バージョンを試す場合は、[EMQX Enterpriseダウンロードサイト](https://www.emqx.com/en/downloads-and-install/enterprise)をご覧ください。

### debパッケージでのインストール

1. 公式ダウンロードページにアクセスし、[**Ubuntu**タブ](https://www.emqx.com/en/downloads-and-install/enterprise?os=Ubuntu)を選択します。
2. インストールしたいEMQXのバージョンを選択します。**パッケージタイプ**のドロップダウンから、UbuntuのバージョンとCPUアーキテクチャに合った`deb`パッケージを選択してください。
3. 下のリンクをクリックしてダウンロードします。コマンドラインでのダウンロードおよびインストール手順も参照可能です。

#### EMQXの起動

systemdサービスとしてEMQXを起動します。

```bash
sudo systemctl start emqx
```

::: tip
EMQX 6.3.0以降、`EMQX_SECURITY_PROFILE`などの起動時環境変数は`/etc/emqx/emqx.env`に設定してください。`emqx`コマンドはサービス起動、フォアグラウンド起動、`emqx ctl`実行時にこのファイルを読み込みます。パッケージアップグレード時もこのファイルの変更は保持されます。起動時環境変数の変更を反映するにはEMQXノードを再起動してください。[起動時環境変数](../../guides/configuration/configuration.md#boot-time-environment-variables)を参照ください。
:::

#### EMQXのアンインストール

EMQXをアンインストールするには、以下を実行してください：

```
sudo apt remove --purge emqx-enterprise
```

### tar.gzパッケージでのインストール

1. 公式ダウンロードページにアクセスし、[**Ubuntu**タブ](https://www.emqx.com/en/downloads-and-install/enterprise?os=Ubuntu)を選択します。
2. インストールしたいEMQXのバージョンを選択します。**パッケージタイプ**のドロップダウンから、UbuntuのバージョンとCPUアーキテクチャに合った`tar.gz`パッケージを選択してください。
3. 下のリンクをクリックしてダウンロードします。コマンドラインでのダウンロードおよびインストール手順も参照可能です。

#### EMQXの起動

インストール後、以下のコマンドでEMQXを起動します。

```bash
./emqx/bin/emqx foreground
```
