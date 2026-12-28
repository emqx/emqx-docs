---
description: "MQTTX CLI、MQTTX Desktop、MQTTX Web、または EMQX Dashboard を使用して MQTT 接続とメッセージ配信をテストします。"
---

# MQTT 接続とメッセージの送受信をテストする

MQTTX CLI、MQTTX Desktop、またはブラウザークライアントを使用して MQTT 接続とメッセージの配信を確認します。環境に適したツールを選択してください。別のクライアントからパブリッシュする前にサブスクライバーを接続し、その受信側で正確なペイロードを確認します。これらのテストにより、接続や権限の問題とアプリケーションのメッセージ処理に関する問題を切り分けられます。

<a id="prerequisites"></a>

## 前提条件

実行中の[クイックスタート用ブローカー](../../get-started/quick-start.md)、または運用担当者から提供されたブローカーアドレス、リスナーポート、認証情報、トピック権限を用意します。以下のコマンドでは MQTTX CLI 1.13.0、MQTT 5、および `127.0.0.1:1883` のローカルブローカーを使用します。手元のコンピューターで実行してください。コンテナ内の `127.0.0.1` はコンテナ自体を指します。

パブリッシャーとサブスクライバーには異なるクライアント ID を使用します。ブローカーを他のユーザーと共有している場合は、競合を避けるためサンプルの各クライアント ID に個人用またはランダムなサフィックスを付けてください。セキュリティ保護された環境ではローカル接続設定をそのままコピーせず、適切な認証情報と TLS オプションを追加します。

<a id="test-with-mqttx-cli"></a>

## MQTTX CLI でテストする

テストを実行する前に [MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation) をインストールします。

<a id="verify-the-connection"></a>

### 接続を確認する

1. メッセージを送受信する前に、手元のコンピューターで以下のコマンドを実行して接続を確認します。

   ```bash
   mqttx conn -h 127.0.0.1 -p 1883 -V 5.0 -i cli-connect
   ```

2. MQTTX に **Connected** が表示されるまで待ちます。この結果だけではトピックへのアクセス権限やメッセージ配信を確認できません。接続に失敗した場合は、[接続の確認事項](#if-the-message-does-not-arrive)を参照してください。
3. [任意] EMQX Dashboard にアクセスできる場合は、**Monitoring** -> **Clients** でクライアント ID `cli-connect` を探し、対象のブローカーに到達していることを確認します。

4. Ctrl+C でクライアントを切断してから、個別のパブリッシャーとサブスクライバーを使用する手順に進みます。

<a id="verify-message-delivery"></a>

### メッセージ配信を確認する

1. ターミナル 1 でサブスクライブし、MQTTX が接続とサブスクリプションの成功を報告するまで待ちます。

   ```bash
   mqttx sub -h 127.0.0.1 -p 1883 -V 5.0 -i cli-subscriber \
     -t test/mqtt -q 1 -v
   ```

2. ターミナル 1 を実行したままにします。ターミナル 2 で一意のペイロードをパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i cli-publisher \
     -t test/mqtt -q 1 -m '{"message":"hello-001"}'
   ```

3. ターミナル 1 にトピック `test/mqtt` とペイロード `{"message":"hello-001"}` が表示されることを確認します。接続の成功だけでは配信を確認できません。メッセージが届かない場合は、[クライアントテストの確認事項](#if-the-message-does-not-arrive)を参照してください。
4. 確認後、ターミナル 1 で Ctrl+C を押してサブスクライバーを停止します。

CLI の各オプションは [サブスクライブ](https://mqttx.app/docs/cli/get-started#subscribe) と [パブリッシュ](https://mqttx.app/docs/cli/get-started#publish) のリファレンスを参照してください。複数のトピックを対象とするテストは[ワイルドカードの使用](../../get-started/topics-and-wildcards.md)を参照してください。

これらのコマンドはセッションの保持や Retain 付きパブリッシュを要求しないため、オフラインセッションや保持値を意図的に残すことはありません。

<a id="test-with-mqttx-desktop"></a>

## MQTTX Desktop でテストする

[MQTTX Desktop](https://mqttx.app/) をインストールします。詳細は [MQTTX のダウンロードとインストール](https://mqttx.app/docs/downloading-and-installation) を参照してください。以下の手順では MQTTX Desktop v1.13.1 とローカルのクイックスタート用ブローカーを使用します。

<a id="connect-the-subscriber"></a>

### サブスクライバーを接続する

1. **+** -> **New Connection** を選択します。
2. ローカルのテスト接続を設定します。

   | 設定 | 値 |
   | --- | --- |
   | Name | `Test Subscriber` |
   | Client ID | `desktop-subscriber` |
   | Transport | `mqtt://` |
   | Host | デフォルトの `broker.emqx.io` を `127.0.0.1` に置き換える |
   | Port | `1883` |
   | MQTT Version | `5.0` |
   | SSL/TLS | このループバックテストでは無効 |
   | Auto Reconnect | 無効 |

   MQTT ホストポートを変更した場合は、そのポートを使用してください。セキュリティ保護されたブローカーでは、必要な認証情報と TLS 設定を使用します。

   **Name** は MQTTX で接続を識別するための名前です。**Client ID** はブローカーでクライアントを識別するための ID です。

   ![ローカルのテスト用サブスクライバーに対する MQTTX Desktop の接続設定](./assets/mqttx-desktop-connection-settings.png)

3. サブスクライバーを接続し、接続が成功することを確認します。
4. **New Subscription** を選択し、トピック `test/mqtt` と QoS 1 を入力して確認します。パブリッシュする前にサブスクリプションが成功するまで待ってください。

<a id="publish-and-verify-delivery"></a>

### パブリッシュして配信を確認する

1. 2 つ目の接続 `Test Publisher` を作成し、クライアント ID `desktop-publisher` と同じブローカー設定を指定して接続します。
2. パブリッシャーを選択し、メッセージ入力欄のトピックを `test/mqtt`、ペイロードを `{"message":"hello-002"}` に置き換えます。QoS 1 を設定し、Retain はオフのままにしてメッセージを送信します。

   送信する前に両方の値を確認します。接続を切り替えた場合、メッセージ入力欄に以前のトピックやペイロードが残っていることがあります。

3. サブスクライバーの **Received** タブを選択します。トピック `test/mqtt` とペイロード `{"message":"hello-002"}` が表示されることを確認します。
4. 終了したら両方のクライアントを切断します。

   ![切断後の MQTTX Desktop のサブスクライバーに表示された受信テストメッセージ](./assets/mqttx-desktop-received-message.png)

MQTTX Desktop のその他の操作は、[パブリッシュとサブスクリプション](https://mqttx.app/docs/get-started#publish-and-subscription)を参照してください。

このローカルテスト以外で使用する接続パラメーターについては [MQTT の接続設定](../mqtt/basics.md#mqtt-connection-settings)を参照してください。

<a id="test-with-mqttx-web"></a>

## MQTTX Web でテストする

手元のコンピューターに [MQTTX CLI](https://mqttx.app/docs/cli/downloading-and-installation) をインストールします。MQTTX Web をサブスクライバーとして使用しながら、CLI でテストメッセージをパブリッシュします。

[MQTTX Web クライアント](https://mqttx.app/web)は MQTT over WebSocket を使用します。ローカルのクイックスタート用ブローカーでは以下のポートを使用します。

- `1883`: CLI および Desktop の例で使用する MQTT over TCP 用。
- `8083`: ブラウザークライアント用の暗号化されていない MQTT over WebSocket（パスは `/mqtt`）。
- `18083`: EMQX Dashboard の管理インターフェース用。

クイックスタートの Docker コマンドでは、ポート `1883` と `18083` のみが手元のコンピューターにマッピングされます。MQTTX Web でテストする前にコンテナのポート `8083` もコンピューターのポートにマッピングするか、すでにアクセス可能なセキュア WebSocket リスナーを使用してください。[Docker ネットワーク](../../get-started/deploy/install-docker.md)と[リスナーの設定](../../guides/configuration/listener.md)を参照してください。

Web ページが HTTPS で提供されている場合、ブラウザーが暗号化されていない `ws://` 接続をブロックすることがあります。ブラウザーが信頼する証明書を備えた適切な `wss://` リスナー、またはローカルで提供される互換性のあるクライアントを使用します。TCP の TLS を有効にしてもセキュア WebSocket リスナーは自動的に設定されません。

1. MQTTX Web を開き、クライアント ID `web-subscriber`、ブローカーのホスト、WebSocket トランスポート、リスナーのポートとパスを指定して接続を設定します。ローカルで提供されたクライアントから暗号化されていないローカルリスナーに接続する場合は、ホスト `127.0.0.1`、ポート `8083`、パス `/mqtt` を使用します。マッピングしたホストポートが `8083` と異なる場合はそちらを使用してください。
2. 接続し、接続が成功することを確認します。QoS 1 で `test/mqtt` をサブスクライブし、サブスクリプションが成功するまで待ちます。
3. ブラウザークライアントを接続したままにします。手元のコンピューターの別のターミナルから、TCP リスナーを介して同じローカルブローカーにパブリッシュします。

   ```bash
   mqttx pub -h 127.0.0.1 -p 1883 -V 5.0 -i web-publisher \
     -t test/mqtt -q 1 -m '{"message":"hello-web-001"}'
   ```

   別の環境ではホストと TCP ポートを置き換え、必要な認証情報と TLS 設定を指定します。パブリッシャーにはブラウザークライアントの WebSocket ポートではなく TCP ポートを使用します。

4. MQTTX Web で受信メッセージのトピックが `test/mqtt`、ペイロードが `{"message":"hello-web-001"}` であることを確認します。接続済み状態だけではメッセージ配信を確認できません。
5. 終了したらブラウザークライアントを切断します。

MQTTX Web の画面例（図のテスト値は上記の手順と異なります）。

![MQTTX Web の画面例（図のテスト値は上記の手順と異なります）。](./assets/mqtt-x-web.png)

<a id="test-with-the-dashboard-websocket-client"></a>

## Dashboard の WebSocket クライアントでテストする

ローカルのクイックスタート用ブローカーでテストする前に、[MQTTX Web でテストする](#test-with-mqttx-web)で説明されているように WebSocket ポート `8083` をホストポートにマッピングします。クイックスタートの Docker コマンドでマッピングされるのはポート `1883` と `18083` のみです。

このツールはブラウザーから接続します。ブローカーがリモートサーバー上で実行されている場合、ツールの `localhost` はリモートサーバーではなくブラウザーが実行されているコンピューターを指します。ブラウザーから設定済みリスナーにアクセスできる必要があります。Dashboard へのアクセスだけではその接続性を保証できません。

1. EMQX Dashboard を開き、[WebSocket クライアント](../../guides/dashboard/diagnose.md#websocket-client)を使用します。ブローカーの WebSocket 接続設定を入力して接続します。
2. `test/mqtt` をサブスクライブし、サブスクリプションが成功するまで待ちます。
3. 同じブローカーに接続した別のクライアントから、`test/mqtt` にペイロード `hello-003` をパブリッシュします。そのクライアントには異なるクライアント ID を使用します。
4. Dashboard の WebSocket クライアントで受信メッセージのトピックが `test/mqtt`、ペイロードが `hello-003` であることを確認します。
5. 終了したら、Dashboard の WebSocket クライアントとその他のテストクライアントを切断します。

Dashboard の WebSocket クライアントの画面例。

![Dashboard の WebSocket クライアントの画面例。](./assets/Dashboard-Websocket-Client-receive.png)

<a id="if-the-message-does-not-arrive"></a>

## メッセージが届かない場合

| 状況 | 次の確認事項 |
| --- | --- |
| 接続に失敗する | ホスト、リスナーの状態、ポート、トランスポート、TLS の信頼設定、認証情報、MQTT バージョン。 |
| 一方のクライアントが接続すると他方が切断される | クライアント ID の重複。異なる ID を割り当ててください。 |
| 接続は成功するがサブスクリプションが失敗する | サブスクライブ認可と SUBACK の理由コード。 |
| サブスクリプションは成功するがパブリッシュが失敗する | パブリッシュ認可、トピックの有効性、パケットサイズ、PUBACK の理由コード。 |
| どちらも成功するがメッセージを受信できない | パブリッシュの前にサブスクライブし、トピックの大文字小文字とスペルが完全に一致するか比較します。有効期限とフィルタリングを確認します。 |
| ブラウザークライアントのみ失敗する | WebSocket のポートとパス、`ws` と `wss` の違い、証明書の信頼設定、ブラウザーポリシー、ネットワークの到達性。 |

EMQX の[公開 MQTT ブローカー](https://www.emqx.com/en/mqtt/public-mqtt5-broker)は、一時的な機密性のない例にのみ適しています。認証、認可、保持、運用設定を確認するには独自のブローカーを使用してください。

<a id="next-steps"></a>

## 次のステップ

クライアントの ID を確認し、クライアントがパブリッシュまたはサブスクライブできるトピックを制御するには、[クライアント認証](../authentication/index.md)と[クライアント認可](../authorization/index.md)を参照してください。

証明書の信頼設定と暗号化された接続については、[TLS と証明書](../tls/index.md)を参照してください。

[メッセージング機能](../../get-started/messaging/introduction.md)に進むか、[MQTT の概念](../../get-started/messaging/mqtt-concepts.md)を確認して結果を理解します。
