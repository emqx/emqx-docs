# UbuntuへのEMQXインストール

このページでは、UbuntuシステムにEMQXをインストールし起動する方法を案内します。

対応バージョン：

- Ubuntu 26.04（EMQX 6.3.4以降）
- Ubuntu 24.04
- Ubuntu 22.04

::: tip
EMQX 6.3.0以降、APT経由またはDEBパッケージからのEMQXインストールは、Dockerイメージと同じ`/opt/emqx/...`パスを提供します。パスの対応については[ファイルとディレクトリ](./install.md#files-and-directories)を参照してください。
:::

## APTパッケージマネージャーでのインストール

署名付きのv6リポジトリを使用して、APTでEMQX Enterpriseをインストールおよび更新します。EMQXのメジャーバージョンは同時に1つだけ有効にしてください。すでにEMQXがインストールされている場合は、[アップグレード手順](./rolling-upgrades.md)に従ってください。

1. 署名キーのダウンロードとインポートに必要なツールをインストールします。

   ```bash
   sudo apt-get update
   sudo apt-get install -y ca-certificates curl gpg
   ```

2. 公開鍵を専用のAPTキリングに保存します。

   ```bash
   sudo install -d -m 0755 /etc/apt/keyrings
   curl -fsSL https://packages.emqx.io/repo/gpg.key | sudo gpg --dearmor --yes -o /etc/apt/keyrings/emqx-enterprise-keyring.gpg
   sudo chmod 0644 /etc/apt/keyrings/emqx-enterprise-keyring.gpg
   ```

3. v6リポジトリを追加します。APTは`/etc/os-release`からディストリビューションのコードネームを取得します。`signed-by`オプションはこのリポジトリのキーを指定します。

   ```bash
   . /etc/os-release
   echo "deb [signed-by=/etc/apt/keyrings/emqx-enterprise-keyring.gpg] https://packages.emqx.io/repo/apt/emqx-enterprise-v6 $VERSION_CODENAME main" | sudo tee /etc/apt/sources.list.d/emqx-enterprise-v6.list
   ```

4. パッケージリストを更新し、EMQX Enterprise `@EE_VERSION@`をインストールします。

   ```bash
   sudo apt-get update
   sudo apt-get install emqx-enterprise=@EE_VERSION@
   ```

5. EMQXを起動し、ノードが稼働していることを確認します。

   ```bash
   sudo systemctl start emqx
   sudo emqx ctl status
   ```

## 手動パッケージインストール

EMQXはdebパッケージまたはtar.gzパッケージでのインストールをサポートしています。他の対応システムでのインストールや別バージョンを試す場合は、[EMQX Enterpriseダウンロードサイト](https://www.emqx.com/en/downloads-and-install/enterprise)をご覧ください。

### debパッケージでのインストール

1. 公式ダウンロードページにアクセスし、[**Ubuntu**タブ](https://www.emqx.com/en/downloads-and-install/enterprise?os=Ubuntu)を選択します。  
2. インストールしたいEMQXのバージョンを選択します。**パッケージタイプ**のドロップダウンから、UbuntuのバージョンとCPUアーキテクチャに合った`deb`パッケージを選択します。  
3. 下のリンクをクリックしてダウンロードします。コマンドラインでのダウンロードとインストール手順も参照可能です。

#### EMQXの起動

systemdサービスとしてEMQXを起動します。

```bash
sudo systemctl start emqx
```

::: tip
EMQX 6.3.0以降、`EMQX_SECURITY_PROFILE`などの起動時環境変数は`/etc/emqx/emqx.env`に設定してください。`emqx`コマンドはサービス起動、フォアグラウンド起動、`emqx ctl`実行時にこのファイルを読み込みます。パッケージアップグレード時もこのファイルの変更は保持されます。起動時環境変数の変更を反映するにはEMQXノードを再起動してください。[起動時環境変数](../../guides/configuration/configuration.md#boot-time-environment-variables)を参照してください。
:::

#### EMQXのアンインストール

EMQXをアンインストールするには、以下を実行します。

```
sudo apt remove --purge emqx-enterprise
```

### tar.gzパッケージでのインストール

1. 公式ダウンロードページにアクセスし、[**Ubuntu**タブ](https://www.emqx.com/en/downloads-and-install/enterprise?os=Ubuntu)を選択します。  
2. インストールしたいEMQXのバージョンを選択します。**パッケージタイプ**のドロップダウンから、UbuntuのバージョンとCPUアーキテクチャに合った`tar.gz`パッケージを選択します。  
3. 下のリンクをクリックしてダウンロードします。コマンドラインでのダウンロードとインストール手順も参照可能です。

#### EMQXの起動

インストール後、以下のコマンドでEMQXを起動します。

```bash
./emqx/bin/emqx foreground
```
