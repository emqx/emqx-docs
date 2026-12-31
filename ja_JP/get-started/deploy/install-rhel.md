# CentOS/RHELへのEMQXインストール

このページでは、CentOS/RHELシステムにEMQXをインストールし起動する手順を案内します。

対応バージョン：

- Amazon Linux 2023
- Rocky Linux 10 (RHEL 10)
- Rocky Linux 9 (RHEL 9)
- Rocky Linux 8 (RHEL 8)

他のシステムへのインストールや別バージョンのインストールについては、詳細情報が記載されている[EMQX Enterpriseダウンロードサイト](https://www.emqx.com/en/downloads-and-install/enterprise)をご参照ください。

::: tip
EMQX 6.3.0以降、RPMインストールはDockerイメージと同じ`/opt/emqx/...`パスをサポートしています。パスの対応については[ファイルとディレクトリ](./install.md#files-and-directories)をご覧ください。
:::

## DNFによるインストール

署名付きのv6リポジトリを使用して、DNFでEMQX Enterpriseをインストールおよび更新します。EMQXのメジャーバージョンは同時に1つだけ有効にしてください。すでにEMQXがインストールされている場合は、[アップグレード手順](./rolling-upgrades.md)に従ってください。

1. `/etc/yum.repos.d/emqx-enterprise-v6.repo`を作成し、以下の内容を記述します。RHELまたはRocky Linux 9の場合は`el/9`を使用してください。バージョン8および10の場合は、それぞれ`el/8`または`el/10`に置き換えます。Amazon Linux 2023の場合は`amzn/2023`を使用します。`$basearch`は変更せず、DNFがCPUアーキテクチャを自動選択できるようにしてください。

   ```ini
   [emqx-enterprise-v6]
   name=EMQX Enterprise v6
   baseurl=https://packages.emqx.io/repo/rpm/emqx-enterprise-v6/el/9/$basearch
   gpgcheck=1
   repo_gpgcheck=1
   gpgkey=https://packages.emqx.io/repo/gpg.key
   enabled=1
   ```

2. EMQX Enterpriseの`@EE_VERSION@`をインストールします。DNFはリポジトリメタデータとRPMパッケージの両方の署名を検証します。

   ```bash
   sudo dnf install emqx-enterprise-@EE_VERSION@
   ```

3. EMQXを起動し、ノードが稼働していることを確認します。

   ```bash
   sudo systemctl start emqx
   sudo emqx ctl status
   ```

## rpmによるインストール

1. 公式ダウンロードページの[**CentOS/RHEL**タブ](https://www.emqx.com/en/downloads-and-install/enterprise?os=RHEL)にアクセスします。  
2. 最新バージョン`@EE_VERSION@`を選択し、**パッケージタイプ**のドロップダウンから、ご利用のRHEL互換ディストリビューションのバージョンおよびCPUアーキテクチャに合った`rpm`パッケージを選択します。  
3. 下のリンクをクリックしてダウンロードします。コマンドラインでのダウンロードおよびインストール手順もご利用いただけます。

### EMQXの起動

systemdサービスとしてEMQXを起動します。

```bash
sudo systemctl start emqx
```

::: tip
EMQX 6.3.0以降、`EMQX_SECURITY_PROFILE`などの起動時環境変数は`/etc/emqx/emqx.env`に設定してください。`emqx`コマンドはサービス起動、フォアグラウンド起動、`emqx ctl`実行時にこのファイルを読み込みます。パッケージのアップグレード時もこのファイルの変更は保持されます。起動時環境変数の変更を反映するにはEMQXノードを再起動してください。[起動時環境変数](../../guides/configuration/configuration.md#boot-time-environment-variables)を参照してください。
:::

### EMQXのアンインストール

EMQXをアンインストールするには、以下を実行します。

```
sudo dnf remove emqx-enterprise
```

## tar.gzによるインストール

1. 公式ダウンロードページの[**CentOS/RHEL**タブ](https://www.emqx.com/en/downloads-and-install/enterprise?os=RHEL)にアクセスします。  
2. 最新バージョン`@EE_VERSION@`を選択し、**パッケージタイプ**のドロップダウンから、ご利用のRHEL互換ディストリビューションのバージョンおよびCPUアーキテクチャに合った`tar.gz`パッケージを選択します。  
3. 下のリンクをクリックしてダウンロードします。コマンドラインでのダウンロードおよびインストール手順もご利用いただけます。

### EMQXの起動

インストール後、以下のコマンドでEMQXを起動します。

```bash
./emqx/bin/emqx foreground
```
