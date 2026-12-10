# UbuntuへのEMQXインストール

このページでは、UbuntuシステムにEMQXをインストールし起動する方法を案内します。

対応バージョン：

- Ubuntu 26.04（EMQX 6.1.6以降）
- Ubuntu 24.04
- Ubuntu 22.04

## Aptパッケージマネージャーでのインストール

EMQXのAptリポジトリでは、Ubuntu 26.04向けのパッケージを提供していません。Ubuntu 26.04でインストールするには、[EMQX Enterpriseダウンロードサイト](https://www.emqx.com/en/downloads-and-install/enterprise?os=Ubuntu)からパッケージをダウンロードし、[手動パッケージインストール](#手動パッケージインストール)の手順に従ってください。

EMQXは、Aptパッケージマネージャーによるインストールをサポートしており、ユーザーの皆様に便利で信頼性の高いEMQXのインストールおよびアップデート管理手段を提供します。以下はaptを使ったEMQXのインストール手順です。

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

EMQXはdebパッケージまたはtar.gzパッケージによるインストールもサポートしています。その他の対応システムへのインストールや別バージョンの試用については、[EMQX Enterpriseダウンロードサイト](https://www.emqx.com/en/downloads-and-install/enterprise)をご参照ください。

### debパッケージでのインストール

1. 公式ダウンロードページの[**Ubuntuタブ**](https://www.emqx.com/en/downloads-and-install/enterprise?os=Ubuntu)にアクセスします。
2. インストールするEMQXのバージョンを選択します。**Package Type**のドロップダウンから、UbuntuのバージョンとCPUアーキテクチャに合った`deb`パッケージを選択します。
3. 下記リンクをクリックしてダウンロードしてください。コマンドラインでのダウンロードおよびインストール手順もご利用いただけます。

#### EMQXの起動

systemdサービスとしてEMQXを起動します。

```bash
sudo systemctl start emqx
```

#### EMQXのアンインストール

EMQXをアンインストールするには、以下のコマンドを実行してください。

```
sudo apt remove --purge emqx
```

### tar.gzパッケージでのインストール

1. 公式ダウンロードページの[**Ubuntuタブ**](https://www.emqx.com/en/downloads-and-install/enterprise?os=Ubuntu)にアクセスします。
2. インストールするEMQXのバージョンを選択します。**Package Type**のドロップダウンから、UbuntuのバージョンとCPUアーキテクチャに合った`tar.gz`パッケージを選択します。
3. 下記リンクをクリックしてダウンロードしてください。コマンドラインでのダウンロードおよびインストール手順もご利用いただけます。

#### EMQXの起動

インストール後、以下のコマンドを実行してEMQXを起動します。

```bash
./emqx/bin/emqx foreground
```
