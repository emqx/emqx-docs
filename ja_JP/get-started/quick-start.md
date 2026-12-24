---
description: "ローカルでEMQX Enterpriseを起動し、メッセージをパブリッシュしてMQTTクライアントで受信します。"
prev: false
---

# クイックスタート: 最初のMQTTメッセージを送信する

お使いのコンピューターでEMQX Enterpriseを起動し、MQTTメッセージをパブリッシュして、別のクライアントで受信します。

テスト環境: EMQX Enterprise 6.3.1; Docker Engine 29.7.2; MQTTX CLI 1.13.0（macOS上のLinux ARM64コンテナ）

## 前提条件

以下が必要です：

- コンピューターでLinuxコンテナを実行するDocker（Docker Engine 28以降）。`docker version`でServerバージョンを確認してください。
- コンピューターに[MQTTX CLI 1.13.0](https://github.com/emqx/MQTTX/releases/tag/v1.13.0)がインストールされていること。OSとアーキテクチャに合った`mqttx-cli`バイナリを使用し、[CLIインストールガイド](https://mqttx.app/docs/cli/downloading-and-installation)に従ってPATHに追加してください。`mqttx --version`で確認できます。
- 2つのターミナルウィンドウと、使用可能なポート`1883`および`18083`。

このパッケージにはシングルノードのCommunity Licenseが含まれています。商用環境での利用を計画する前に[ライセンスの条件と制限](deploy/license.md)を確認してください。インストールパッケージやKubernetes環境の場合は[デプロイ方法の選択](deploy/install-enterprise.md)を参照してください。本チュートリアルは使い捨てのDockerセットアップを使用しています。

::: warning ローカル評価専用
この使い捨てノードは`legacy`セキュリティプロファイルを使用し、認証情報なしでMQTT接続を受け入れます。公開ポートは`127.0.0.1`にバインドされています。外部のコンピューターからアクセス可能にする前に、[セキュリティチェックリスト](../guides/access-control/security-checklist.md)を必ず完了してください。
:::

以下のすべてのコマンドはコンピューター上のターミナルで実行してください。

## EMQXを起動する

ターミナル1で以下を実行します：

```bash
docker run -d --name emqx-quickstart --hostname quickstart.emqx.local -e EMQX_NODE_NAME=emqx@quickstart.emqx.local -e EMQX_SECURITY_PROFILE=legacy -p 127.0.0.1:1883:1883 -p 127.0.0.1:18083:18083 emqx/emqx-enterprise:6.3.1
```

Dockerは必要に応じてイメージをダウンロードし、コンテナを起動してIDを表示します。EMQXの起動完了を以下で確認してください：

```bash
docker exec emqx-quickstart emqx ctl status
```

出力に`emqx@quickstart.emqx.local`ノードが起動済みと表示されたら続行します。起動中の場合は数秒待って再度ステータスコマンドを実行してください。起動エラーがある場合は`docker logs --tail 100 emqx-quickstart`でログを確認してください。

## トピックをサブスクライブする

ターミナル1で、`emqx/quickstart`トピックのメッセージを待機するクライアントを起動します：

```bash
mqttx sub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i emqx-quickstart-sub -t emqx/quickstart
```

`Subscribed to emqx/quickstart`が表示されるまで待ち、このターミナルは開いたままにしておきます。

## メッセージをパブリッシュして受信する

ターミナル2で同じトピックにメッセージを送信します：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i emqx-quickstart-pub -t emqx/quickstart -m hello-emqx-001
```

ターミナル1に戻ると、受信したメッセージが`emqx/quickstart`トピックであることと、以下のペイロードを含むことが確認できます：

```text
hello-emqx-001
```

これでローカルのEMQXブローカーを介してメッセージを送信し、サブスクライバーが受信したことになります。別のペイロードをパブリッシュして、ターミナル1で新しい値を確認してみてください。

続けて[クライアントの接続](connect-client.md)で接続設定を理解・検証し、[パブリッシュとサブスクライブ](publish-subscribe.md)でメッセージ配信の詳細を学習してください。どちらもこのローカルブローカーを再利用します。

## オプション: ダッシュボードを開く

[EMQXダッシュボード](http://127.0.0.1:18083)を開きます。ユーザー名`admin`、パスワード`public`でサインインし、促されたらパスワードを変更してください。[ダッシュボード](../guides/dashboard/introduction.md)ではクライアント、サブスクリプション、ブローカーの活動を確認できます。[クラスター概要](../guides/dashboard/dashboard.md#cluster-overview)では接続数、トピック、サブスクリプション、メッセージのメトリクスを参照できます。

## メッセージが届かない場合

| 表示される内容 | 確認すべきこと |
| --- | --- |
| `Connection refused` または再接続の繰り返し | `docker ps -a --filter name=emqx-quickstart`でコンテナの状態を確認してください。起動中であれば`docker exec emqx-quickstart emqx ctl status`を実行し、ノードが起動済みになるまで待ちます。起動失敗時は`docker logs --tail 100 emqx-quickstart`でログを確認してください。 |
| 接続はできているがメッセージが届かない | ターミナル1でサブスクライバーを起動したままにし、`Subscribed to emqx/quickstart`が表示されていることを確認してください。ターミナル2で再度パブリッシュしてください。両方のMQTTXコマンドで`-h 127.0.0.1`、`-p 1883`（または使用中のMQTTホストポート）、`-t emqx/quickstart`を指定し、クライアントIDはそれぞれ`emqx-quickstart-sub`と`emqx-quickstart-pub`を使い分けてください。 |
| Dockerがポートまたはコンテナ名の競合を報告する | エラーメッセージで競合しているポートまたは名前を確認してください。ホストポートは`127.0.0.1`は維持しつつ変更し、MQTTXの`-p`オプションやダッシュボードのURLも対応して変更してください。名前の競合の場合は`--name`を変更し、その名前を以降のDockerコマンドで使用してください。既存のコンテナは使い捨てのテスト用でデータが不要な場合のみ削除してください。[クリーンアップ](#clean-up)を参照。 |

<!-- 移行対応：詳細なトラブルシューティングページの移行後、ここに正式なリンクを追加予定です。 -->

## クリーンアップ

[クライアントの接続](connect-client.md)を続ける場合はサブスクライバーのみ停止し、ブローカーは起動したままにしてください。学習パス終了後に以下のクリーンアップを実行してください。すでにコンテナを削除している場合は、続行前に[EMQXを起動する](#emqxを起動する)を繰り返してください。再作成されたコンテナは新しいデータで起動します。

ターミナル1でCtrl+Cを押してサブスクライバーを停止します。学習パス終了後に`emqx-quickstart`コンテナを停止・削除してください。削除するとデータおよび匿名ボリュームも削除されます：

```bash
docker stop emqx-quickstart
```

```bash
docker rm -v emqx-quickstart
```

インストールのデータを保持する場合は、[Dockerデプロイガイド](deploy/install-docker.md)に従ってください。

## 次のステップ

- [クライアントの接続](connect-client.md)で接続設定を理解し、[パブリッシュとサブスクライブ](publish-subscribe.md)でトピック、QoS、メッセージ検証を詳しく学習してください。
- MQTTクライアントライブラリを使って[アプリケーションを接続](../develop/connect-emqx/introduction.md)します。
- クライアントアクセスを保護するために、[認証オプションの確認](../develop/authentication/index.md)、[ユーザー名とパスワードの追加](password-authentication.md)、[トピックアクセス制御](topic-permissions.md)を行い、デバイス接続を受け入れる準備をしてください。
- メッセージをPostgreSQLに[保存して検証](../develop/data-integration/data-bridge-pgsql.md)します。
- MQTTX DesktopやWebSocketのテストに使える[テストクライアントの選択](../develop/clients/test-clients.md)や、問題が解決しない場合の[サポート取得](support/technical-support.md)を活用してください。
