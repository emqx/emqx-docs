# UbuntuへのEMQXインストール

このページでは、UbuntuシステムへのEMQXのインストールおよび起動方法について説明します。

対応バージョン：

- Ubuntu 26.04（EMQX 6.0.5以降）
- Ubuntu 24.04
- Ubuntu 22.04

## Aptパッケージマネージャーによるインストール

EMQXのAptリポジトリはUbuntu 26.04向けのパッケージを提供していません。Ubuntu 26.04の場合は、[EMQX Enterpriseダウンロードサイト](https://www.emqx.com/en/downloads-and-install/enterprise?os=Ubuntu)からパッケージをダウンロードし、[手動パッケージインストール](#manual-package-installation)の手順に従ってください。

EMQXは、ユーザーに便利で信頼性の高いEMQXのインストールおよびアップデート管理方法を提供するため、Aptパッケージマネージャーによるインストールをサポートしています。aptを使ったEMQXのインストール手順は以下の通りです：

1. EMQXのaptリポジトリをインストールします：

   ```bash
   curl -s https://packagecloud.io/install/repositories/emqx/emqx-enterprise5/script.deb.sh | sudo bash
   ```

2. EMQXをインストールします：

   ```bash
   sudo apt-get install emqx
   ```

3. EMQXを起動します：

   ```bash
   sudo systemctl start emqx
   ```

## 手動パッケージインストール

EMQXはdebパッケージまたはtar.gzパッケージでのインストールをサポートしています。他の対応システムへのインストールや他バージョンの試用については、[EMQX Enterpriseダウンロードサイト](https://www.emqx.com/en/downloads-and-install/enterprise)をご参照ください。

### debパッケージによるインストール

1. 公式ダウンロードページにアクセスし、[**Ubuntu**タブ](https://www.emqx.com/en/downloads-and-install/enterprise?os=Ubuntu)を選択します。
2. インストールしたいEMQXのバージョンを選択します。**Package Type**のドロップダウンから、UbuntuのバージョンとCPUアーキテクチャに合った`deb`パッケージを選択します。
3. 下のリンクをクリックしてダウンロードします。コマンドラインでのダウンロードおよびインストール手順もご利用いただけます。

#### EMQXの起動

systemdサービスとしてEMQXを起動します。

```bash
sudo systemctl start emqx
```

#### EMQXのアンインストール

EMQXをアンインストールするには、以下のコマンドを実行します：

```
sudo apt remove --purge emqx
```

### tar.gzパッケージによるインストール

1. 公式ダウンロードページにアクセスし、[**Ubuntu**タブ](https://www.emqx.com/en/downloads-and-install/enterprise?os=Ubuntu)を選択します。
2. インストールしたいEMQXのバージョンを選択します。**Package Type**のドロップダウンから、UbuntuのバージョンとCPUアーキテクチャに合った`tar.gz`パッケージを選択します。
3. 下のリンクをクリックしてダウンロードします。コマンドラインでのダウンロードおよびインストール手順もご利用いただけます。

#### EMQXの起動

インストール後、以下のコマンドを実行してEMQXを起動します。

```bash
./emqx/bin/emqx foreground
```
