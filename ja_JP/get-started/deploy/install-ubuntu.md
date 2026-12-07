# UbuntuへのEMQXインストール

このページでは、UbuntuシステムへのEMQXのインストールおよび起動方法について説明します。

対応バージョン：

- Ubuntu 26.04
- Ubuntu 24.04
- Ubuntu 22.04
- Ubuntu 20.04

## Aptパッケージマネージャーによるインストール

Ubuntu 26.04の場合は、[EMQX Enterpriseダウンロードサイト](https://www.emqx.com/en/downloads-and-install/enterprise?os=Ubuntu)からパッケージをダウンロードし、以下の[手動パッケージインストール](#manual-package-installation)手順に従ってください。

EMQXは、ユーザーの利便性と信頼性を高めるために、Aptパッケージマネージャーによるインストールをサポートしています。Aptを使ったEMQXのインストール方法は以下の通りです：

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

EMQXはdebパッケージまたはtar.gzパッケージによるインストールをサポートしています。他の対応システムでのインストールや別バージョンの試用については、[EMQX Enterpriseダウンロードサイト](https://www.emqx.com/en/downloads-and-install/enterprise)をご参照ください。

### debパッケージによるインストール

1. 公式ダウンロードページにアクセスし、[**Ubuntu**タブ](https://www.emqx.com/en/downloads-and-install/enterprise?os=Ubuntu)を選択します。
2. インストールしたいEMQXのバージョンを選択し、**Package Type**のドロップダウンから必要なバージョンとCPUアーキテクチャに応じて`deb`パッケージを選択します。
3. ダウンロードリンクをクリックして取得します。コマンドラインガイドの手順に従ってダウンロードおよびインストールすることも可能です。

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
2. インストールしたいEMQXのバージョンを選択し、**Package Type**のドロップダウンから必要なバージョンとCPUアーキテクチャに応じて`tar.gz`パッケージを選択します。
3. ダウンロードリンクをクリックして取得します。コマンドラインガイドの手順に従ってダウンロードおよびインストールすることも可能です。

#### EMQXの起動

インストール後、以下のコマンドでEMQXを起動します。

```bash
./emqx/bin/emqx foreground
```
