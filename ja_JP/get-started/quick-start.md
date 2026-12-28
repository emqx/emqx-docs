---
description: "EMQX Enterprise をローカルで起動し、メッセージをパブリッシュして MQTT クライアントで受信します。"
prev: false
---

# クイックスタート：初めての MQTT メッセージを送信する

手元のコンピューターで EMQX Enterprise を起動し、MQTT メッセージをパブリッシュして 2 つ目のクライアントで受信します。

検証済みの環境：EMQX Enterprise 6.3.1、Docker Engine 29.7.2、MQTTX CLI 1.13.0（macOS 上の Linux ARM64 コンテナ）。

<a id="prerequisites"></a>

## 前提条件

以下を用意する必要があります。

- 手元のコンピューターで Linux コンテナを実行する Docker。Docker Engine 28 以降を使用します。`docker version` で Server バージョンを確認してください。
- 手元のコンピューターにインストールされた [MQTTX CLI 1.13.0](https://github.com/emqx/MQTTX/releases/tag/v1.13.0)。OS とアーキテクチャに適した `mqttx-cli` バイナリを使用し、[CLI インストールガイド](https://mqttx.app/docs/cli/downloading-and-installation)に従って PATH に追加します。`mqttx --version` で確認してください。
- 2 つのターミナルウィンドウと、利用可能なポート `1883` および `18083`。

パッケージには単一ノード用の Community License が含まれます。本番環境へのデプロイメントを計画する前に[ライセンスの条件と制限](deploy/license.md)を参照してください。インストールパッケージや Kubernetes については[デプロイメント方法を選択する](deploy/install-enterprise.md)を参照してください。このチュートリアルでは一時的な Docker 環境を使用します。

::: warning ローカルでの評価専用
この一時的なノードでは `legacy` セキュリティプロファイルを使用し、認証情報なしで MQTT 接続を受け付けます。公開ポートは `127.0.0.1` にバインドされます。他のコンピューターにアクセス可能な環境を公開する前に、[セキュリティチェックリスト](../guides/access-control/security-checklist.md)を完了してください。
:::

以下のすべてのコマンドを手元のコンピューターのターミナルで実行します。

<a id="start-emqx"></a>

## EMQX を起動する

ターミナル 1 で以下を実行します。

```bash
docker run -d --name emqx-quickstart --hostname quickstart.emqx.local -e EMQX_NODE_NAME=emqx@quickstart.emqx.local -e EMQX_SECURITY_PROFILE=legacy -p 127.0.0.1:1883:1883 -p 127.0.0.1:18083:18083 emqx/emqx-enterprise:6.3.1
```

Docker は必要に応じてイメージをダウンロードし、コンテナを起動してその ID を出力します。EMQX の起動が完了したことを確認します。

```bash
docker exec emqx-quickstart emqx ctl status
```

ノード `emqx@quickstart.emqx.local` の起動が完了したことが出力されたら続行します。起動中の場合は数秒待ってからステータスコマンドを再実行します。起動エラーが発生した場合は `docker logs --tail 100 emqx-quickstart` を確認してください。

<a id="subscribe-to-a-topic"></a>

## トピックをサブスクライブする

ターミナル 1 で `emqx/quickstart` のメッセージを待機するクライアントを起動します。

```bash
mqttx sub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i emqx-quickstart-sub -t emqx/quickstart
```

`Subscribed to emqx/quickstart` と表示されるまで待ち、このターミナルを実行したままにします。

<a id="publish-and-receive-a-message"></a>

## メッセージをパブリッシュして受信する

ターミナル 2 で同じトピックにメッセージを送信します。

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i emqx-quickstart-pub -t emqx/quickstart -m hello-emqx-001
```

ターミナル 1 に戻ります。受信メッセージにはトピック `emqx/quickstart` と以下のペイロードが含まれるはずです。

```text
hello-emqx-001
```

これでローカルの EMQX ブローカーを介してサブスクライバーにメッセージを送信できました。再試行するには別のペイロードをパブリッシュし、ターミナル 1 で新しい値を確認します。

[クライアントを接続する](connect-client.md)に進んで接続設定を理解し、確認した後、[パブリッシュとサブスクライブ](publish-subscribe.md)でメッセージ配信をさらに詳しく確認します。どちらの手順もこのローカルブローカーを再利用します。

<a id="optional-open-the-dashboard"></a>

## 任意：Dashboard を開く

[EMQX Dashboard](http://127.0.0.1:18083) を開きます。ユーザー名 `admin`、パスワード `public` でログインし、要求されたらパスワードを変更します。[Dashboard](../guides/dashboard/introduction.md) ではクライアント、サブスクリプション、ブローカーのアクティビティを確認できます。

<a id="if-the-message-does-not-arrive"></a>

## メッセージが届かない場合

| 状況 | 確認事項 |
| --- | --- |
| `Connection refused` または再接続が繰り返される | `docker ps -a --filter name=emqx-quickstart` でコンテナの状態を確認します。実行中であれば `docker exec emqx-quickstart emqx ctl status` を実行してノードが起動するまで待ちます。起動に失敗した場合は `docker logs --tail 100 emqx-quickstart` を確認します。 |
| 接続済みだがメッセージが届かない | ターミナル 1 でサブスクライバーを実行したままにし、`Subscribed to emqx/quickstart` の表示を待ってから、ターミナル 2 で再度パブリッシュします。両方の MQTTX コマンドで `-h 127.0.0.1`、`-p 1883`（または変更後の MQTT ホストポート）、`-t emqx/quickstart` を使用します。それぞれの `-i` オプションで異なるクライアント ID `emqx-quickstart-sub` と `emqx-quickstart-pub` を維持します。 |
| Docker がポートまたはコンテナ名の競合を報告する | Docker のエラーで競合しているポートや名前を確認します。`127.0.0.1` とコンテナポートは変更せず、ホストポートを変更します。MQTT の場合は MQTTX の `-p`、Dashboard の場合はブラウザーの URL を更新します。名前が競合する場合は `--name` を変更し、以降の Docker コマンドでその名前を使用します。既存のコンテナを削除するのは、一時的なテストコンテナであり、そのデータが不要な場合に限ります。[クリーンアップ](#clean-up)を参照してください。 |

<!-- Migration follow-up: After the detailed troubleshooting pages are migrated, add links here to the approved destinations for content/en/troubleshoot/client-disconnections.md and content/en/troubleshoot/docker-startup.md. Verify final routes and anchors before adding reader-facing links. -->

<a id="clean-up"></a>

## クリーンアップ

[クライアントを接続する](connect-client.md)に進む場合は、サブスクライバーを停止しますがブローカーは実行したままにします。学習を終えた後で以下のクリーンアップを完了します。コンテナをすでに削除している場合は、続行する前に [EMQX の起動](#start-emqx)を繰り返してください。再作成されたコンテナは新規データで起動します。

ターミナル 1 で Ctrl+C を押してサブスクライバーを停止します。学習を終えたら `emqx-quickstart` コンテナを停止し、削除します。削除するとコンテナのデータとアタッチされている匿名ボリュームが削除されます。

```bash
docker stop emqx-quickstart
```

```bash
docker rm -v emqx-quickstart
```

インストール環境のデータを保持するには、[Docker デプロイメントガイド](deploy/install-docker.md)に従ってください。

<a id="next-steps"></a>

## 次のステップ

- [クライアントを接続する](connect-client.md)に進んで接続設定を理解し、続いて[パブリッシュとサブスクライブ](publish-subscribe.md)でトピック、QoS、メッセージの確認方法を学習します。
- MQTT クライアントライブラリで[アプリケーションを接続する](../develop/connect-emqx/introduction.md)。
- デバイス接続を受け入れる前にクライアントアクセスを保護するため、[認証オプションを確認する](../develop/authentication/index.md)、[ユーザー名とパスワードを追加する](password-authentication.md)、[トピックへのアクセスを制御する](topic-permissions.md)。
- [PostgreSQL にメッセージを保存する](../develop/data-integration/data-bridge-pgsql.md)ことでデータベース内のメッセージを確認します。
- MQTTX Desktop や WebSocket のテスト用に[テストクライアントを選択する](../develop/clients/test-clients.md)。問題が解決しない場合は[サポートを受ける](support/technical-support.md)。
