# CentOS/RHELへのEMQXインストール

このページでは、CentOS/RHELシステムへのEMQXのインストールおよび起動方法について説明します。

対応バージョン：

- Amazon Linux 2023
- Amazon Linux 2
- Rocky Linux 10 (RHEL 10)（EMQX 5.10.5以降）
- CentOS 7（RHEL 7、x86_64のみ）
- Rocky Linux 9（RHEL 9）
- Rocky Linux 8（RHEL 8）

以下のセクションでは、公式ダウンロードサイトから最新バージョンのEMQXをダウンロードする方法を示します。他のシステムへのインストールや別バージョンのインストールについては、[EMQX Enterpriseダウンロードサイト](https://www.emqx.com/en/downloads-and-install/enterprise)をご参照ください。

## rpmによるインストール

1. 公式ダウンロードページの[**CentOS/RHELタブ**](https://www.emqx.com/en/downloads-and-install/enterprise?os=RHEL)にアクセスします。
2. インストールしたいEMQXのバージョンを選択します。**Package Type**のドロップダウンから、RHEL互換のディストリビューションバージョンおよびCPUアーキテクチャに合った`rpm`パッケージを選択してください。
3. 下のリンクをクリックしてダウンロードします。コマンドラインによるダウンロードおよびインストール手順も併せてご利用いただけます。

### EMQXの起動

systemdサービスとしてEMQXを起動します。

```bash
sudo systemctl start emqx
```

### EMQXのアンインストール

EMQXをアンインストールするには、以下のコマンドを実行してください。

```
sudo yum remove emqx
```

## tar.gzによるインストール

1. 公式ダウンロードページの[**CentOS/RHELタブ**](https://www.emqx.com/en/downloads-and-install/enterprise?os=RHEL)にアクセスします。
2. インストールしたいEMQXのバージョンを選択します。**Package Type**のドロップダウンから、RHEL互換のディストリビューションバージョンおよびCPUアーキテクチャに合った`tar.gz`パッケージを選択してください。
3. 下のリンクをクリックしてダウンロードします。コマンドラインによるダウンロードおよびインストール手順も併せてご利用いただけます。

### EMQXの起動

インストール後、以下のコマンドを実行してEMQXを起動します。

```bash
./emqx/bin/emqx foreground
```
