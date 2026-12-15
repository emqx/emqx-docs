# macOSへのEMQXインストール

このページでは、macOS上でZIPファイルを使ってEMQXをインストールし、起動する方法を案内します。

Apple Silicon（arm64）でサポートされているバージョン：

- macOS 26
- macOS 15

EMQX は、macOS 15 と macOS 26 向けにそれぞれ arm64 ZIP パッケージを提供しています。macOS 15パッケージはmacOS 15.0以降が必要で、macOS 14（Sonoma）では動作しません。コンテナでのデプロイメントには、[Dockerインストールガイド](./install-docker.md)をご利用ください。

他のシステムへのインストールや別バージョンのインストールについては、[EMQX Enterpriseダウンロードサイト](https://www.emqx.com/en/downloads-and-install/enterprise)をご覧ください。

## EMQX Enterpriseのインストール

1. ダウンロードサイトにアクセスし、[**macOS**タブ](https://www.emqx.com/en/downloads-and-install/enterprise?os=macOS)を選択します。
2. バージョン`@EE_VERSION@`を選択し、**Package Type**のドロップダウンからお使いのシステムに対応したmacOS 15 arm64またはmacOS 26 arm64のZIPパッケージを選択します。
3. 下のリンクをクリックしてダウンロードします。ページ内のコマンド指示に従うことも可能です。

## EMQXの起動と停止

EMQXはデーモンモード、フォアグラウンドモード、またはインタラクティブモードで起動できます。デフォルト設定では、同時に1インスタンスのみ起動可能です。

```bash
# デーモンとして起動
./bin/emqx start

# フォアグラウンドで起動
./bin/emqx foreground

# インタラクティブモードで起動（Erlangシェル付き）
./bin/emqx console
```

起動に成功すると、フォアグラウンドまたはインタラクティブモードの場合、以下のメッセージが表示されます：

```bash
EMQX Enterprise @EE_VERSION@ is running now!
```

また、本番環境の運用者向けの警告メッセージが表示されることがありますが、テストや実験、クライアント開発のためのローカル環境での利用であれば無視して問題ありません：

```bash
ERROR: DB Backend is RLOG, but an incompatible OTP version has been detected. Falling back to using Mnesia DB backend.
WARNING: ulimit -n is 256; 1024 is the recommended minimum.
WARNING: Default (insecure) Erlang cookie is in use.
WARNING: Configure node.cookie in /path/to/emqx/etc/emqx.conf or override from environment variable EMQX_NODE__COOKIE
WARNING: NOTE: Use the same cookie for all nodes in the cluster.
```

EMQXの状態は以下のコマンドで確認できます：

```bash
./bin/emqx ctl status
```

ウェブブラウザを起動し、アドレスバーに `http://localhost:18083/`（`localhost`はIPアドレスに置き換え可能）を入力すると、[EMQXダッシュボード](../../guides/dashboard/introduction.md)にアクセスできます。ここからクライアントへの接続や稼働状況の確認が可能です。

デフォルトのユーザー名とパスワードはそれぞれ `admin` と `public` です。ログイン後にパスワードの変更を求められます。

EMQXを停止するには：

* デーモンモードで起動している場合は、`emqx stop` または `bin/emqx stop` を使用します。
* フォアグラウンドモードの場合は、Ctrl+Cを押します。
* インタラクティブモードの場合は、Ctrl+Cを2回押します。
