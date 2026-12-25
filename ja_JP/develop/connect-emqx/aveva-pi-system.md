# PI Connector for MQTT を EMQX に接続する

既存の AVEVA PI Connector for MQTT 環境のブローカーとして EMQX を使用します。PI Connector は MQTT クライアントとしてサブスクライブし、サポートされる Sparkplug メッセージを PI System に取り込みます。

プレーン JSON をパブリッシュするデバイスの場合は、[HTTP Server Sink を使用して OMF データを PI Web API に送信する](../data-integration/aveva-pi-system.md)を参照してください。AVEVA Adapter for MQTT 環境の場合は、インストール済みのアダプターのドキュメントに記載されているペイロード形式とデータ選択設定を使用します。

<a id="before-you-begin"></a>

## 前提条件

- PI System のデータ送信先が設定された稼働中の PI Connector for MQTT を準備します。サポートされる Sparkplug メッセージとデータソース設定については、インストール済みのバージョンのドキュメントを参照してください。
- 既知のメトリクスを持つ Sparkplug パブリッシャーを準備し、PI Connector のホストから EMQX の MQTT リスナーにアクセスできることを確認します。

<a id="configure-emqx"></a>

## EMQX を設定する

1. ダッシュボードで **Management** -> **Listeners** に移動します。リスナーのアドレスとポートを確認します。本番環境では [MQTT over TLS リスナー](../tls/enable.md)を使用し、ブローカーの証明書を信頼するよう PI Connector を設定してください。
2. **Access Control** -> **Authentication** で、パスワード認証バックエンドに `pi-connector` などの専用ユーザーを作成します。
3. **Access Control** -> **Authorization** で、この ID に必要な Sparkplug トピックフィルターをサブスクライブする権限を付与します。テストグループ名が `FactoryA` の場合は `spBv1.0/FactoryA/#` を使用します。その他のアクセスは環境で必要な操作に制限してください。

<a id="configure-the-pi-connector"></a>

## PI Connector を設定する

PI Data Collection Manager で、EMQX のホスト、リスナーポート、専用ユーザーの認証情報を使用して PI Connector の MQTT データソースを設定します。[AVEVA のデータソース設定ガイド](https://docs.aveva.com/bundle/pi-connector-administration/page/1011362.html)とインストール済みのコネクターバージョンの手順に従い、収集する Sparkplug データを選択してください。EMQX の認可ルールに `spBv1.0/FactoryA/#` を使用してテストグループのサブスクリプションアクセスを許可します。コネクターのバージョンで Client ID を設定できる場合は、`pi-connector-01` などの一意の値を使用します。TLS では、EMQX サーバー証明書に署名した CA を信頼するよう設定します。

<a id="verify-data-collection"></a>

## データ収集を検証する

1. PI Connector を起動します。EMQX ダッシュボードで **Monitoring** -> **Clients** に移動し、PI Connector が想定した ID で接続されていることを確認します。
2. テスト用 Sparkplug パブリッシャーを起動または再起動し、該当する Birth メッセージを送信してから、値が変化した測定データを設定済みの Data トピックにパブリッシュします。
3. PI System Explorer、PI Vision、または PI DataLink で、設定済みのポイントプレフィックス、コネクター名、データソース名、Sparkplug ネームスペース、グループ ID、ノード ID、デバイスメトリクスの場合はデバイス ID、およびメトリクス名を使用して PI ポイントを特定します。想定した値とタイムスタンプを確認してください。データが存在しない場合は、クライアントのサブスクリプション、パブリッシャーのグループと ID、PI Connector のデータソースと送信先の設定を確認します。[AVEVA の PI ポイント命名規則](https://docs.aveva.com/bundle/pi-connector-for-mqtt-sparkplug/page/1010371.html)を参照してください。

EMQX が Sparkplug メッセージを処理する方法は [Sparkplug B](../data-integration/sparkplug.md) を参照してください。PI Connector と Adapter がサポートする入力形式の違いについては、[AVEVA の PI Connector for MQTT の形式ガイダンス](https://pisystem.feedback.aveva.com/ideas/PICNCTRS-I-158)を参照してください。
