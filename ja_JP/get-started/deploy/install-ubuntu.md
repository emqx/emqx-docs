# UbuntuへのEMQXインストール

このページでは、UbuntuシステムにEMQXをインストールし起動する方法をご案内します。

対応バージョン：

- Ubuntu 26.04（EMQX 6.2.4以降）
- Ubuntu 24.04
- Ubuntu 22.04

## Aptパッケージマネージャーによるインストール

EMQXのAptリポジトリはUbuntu 26.04向けのパッケージを提供していません。Ubuntu 26.04の場合は、[EMQX Enterpriseダウンロードサイト](https://www.emqx.com/en/downloads-and-install/enterprise?os=Ubuntu)からパッケージをダウンロードし、[手動パッケージインストール](#manual-package-installation)の手順に従ってください。

EMQXはAptパッケージマネージャーでのインストールをサポートしており、ユーザーの皆様に便利で信頼性の高いEMQXのインストールおよびアップデート管理手段を提供します。以下はaptを使ったEMQXのインストール方法です：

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

EMQXはdebパッケージまたはtar.gzパッケージによるインストールをサポートしています。他の対応システムへのインストールや別バージョンの試用については、[EMQX Enterpriseダウンロードサイト](https://www.emqx.com/en/downloads-and-install/enterprise)をご参照ください。

### debパッケージによるインストール

1. 公式ダウンロードページにアクセスし、[**Ubuntu**タブ](https://www.emqx.com/en/downloads-and-install/enterprise?os=Ubuntu)を選択します。
2. インストールしたいEMQXのバージョンを選択します。**Package Type**のドロップダウンから、UbuntuのバージョンとCPUアーキテクチャに合った`deb`パッケージを選択してください。
3. 下記リンクをクリックしてダウンロードします。コマンドラインでのダウンロードおよびインストール手順もご利用いただけます。

#### EMQXの起動

systemdサービスとしてEMQXを起動します。

```bash
sudo systemctl start emqx
```

#### EMQXのアンインストール

EMQXをアンインストールするには、以下を実行してください。

```
sudo apt remove --purge emqx-enterprise
```

### tar.gzパッケージによるインストール

1. 公式ダウンロードページにアクセスし、[**Ubuntu**タブ](https://www.emqx.com/en/downloads-and-install/enterprise?os=Ubuntu)を選択します。
2. インストールしたいEMQXのバージョンを選択します。**Package Type**のドロップダウンから、UbuntuのバージョンとCPUアーキテクチャに合った`tar.gz`パッケージを選択してください。
3. 下記リンクをクリックしてダウンロードします。コマンドラインでのダウンロードおよびインストール手順もご利用いただけます。

#### EMQXの起動

インストール後、以下のコマンドでEMQXを起動します。

```bash
./emqx/bin/emqx foreground
```
