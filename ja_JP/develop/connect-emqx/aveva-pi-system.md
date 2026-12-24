# EMQXへのPI Connector for MQTTの接続

既存のAVEVA PI Connector for MQTTのデプロイメントに対して、EMQXをブローカーとして使用します。PI ConnectorはMQTTクライアントとしてサブスクライブし、サポートされているSparkplugメッセージをPI Systemに取り込みます。

プレーンなJSONをパブリッシュするデバイスには、[HTTP Server Sinkを使用してOMFデータをPI Web APIに送信](../data-integration/aveva-pi-system.md)してください。AVEVA Adapter for MQTTのデプロイメントでは、インストールされたアダプターのペイロード形式およびデータ選択設定を使用してください。

## はじめる前に

- 宛先としてPI Systemが設定された稼働中のPI Connector for MQTTを準備してください。サポートされているSparkplugメッセージおよびデータソース設定については、インストールされているバージョンのドキュメントを参照してください。
- 既知のメトリックを持つSparkplugパブリッシャーを準備し、PI ConnectorホストがEMQXのMQTTリスナーに接続できることを確認してください。

## EMQXの設定

1. ダッシュボードの **Management** -> **Listeners** に移動し、リスナーのアドレスとポートを確認します。本番環境では[MQTT over TLSリスナー](../tls/enable.md)を使用し、PI Connectorがブローカー証明書を信頼するように設定してください。
2. **Access Control** -> **Authentication** で、パスワード認証バックエンドに `pi-connector` などの専用ユーザーを作成します。
3. **Access Control** -> **Authorization** で、このIDに対して必要なSparkplugトピックフィルターのサブスクライブを許可します。テストグループ名が `FactoryA` の場合は、`spBv1.0/FactoryA/#` を使用してください。その他のアクセスはデプロイメントに必要な操作に制限してください。

## PI Connectorの設定

PI Data Collection Managerで、PI ConnectorのMQTTデータソースにEMQXホスト、リスナーポート、および専用ユーザーの認証情報を設定します。Sparkplugデータの収集には、[AVEVAのデータソース設定ガイド](https://docs.aveva.com/bundle/pi-connector-administration/page/1011362.html)およびインストールされたコネクターのバージョンに応じた手順に従ってください。EMQXの認可ルールには、テストグループのサブスクライブアクセスを許可するために `spBv1.0/FactoryA/#` を使用します。コネクターのバージョンでクライアントID設定が可能な場合は、`pi-connector-01` のような一意の値を使用してください。TLSを使用する場合は、EMQXサーバー証明書を署名したCAを信頼するように設定してください。

## データ収集の検証

1. PI Connectorを起動します。EMQXダッシュボードの **Monitoring** -> **Clients** に移動し、PI Connectorが期待されるIDで接続されていることを確認します。
2. テスト用Sparkplugパブリッシャーを起動または再起動し、該当するバースメッセージを送信した後、設定されたデータトピックで変更されたリーディングをパブリッシュします。
3. PI System Explorer、PI Vision、またはPI DataLinkで、設定したポイントプレフィックス、コネクター名、データソース名、Sparkplugネームスペース、グループID、ノードID、デバイスID（デバイスメトリック用）、およびメトリック名を使用してPIポイントを検索します。期待される値とタイムスタンプを確認してください。データが欠落している場合は、クライアントのサブスクライブ状況、パブリッシャーのグループおよびID、PI Connectorのデータソースおよび宛先設定を確認してください。[AVEVAのPIポイント命名規則](https://docs.aveva.com/bundle/pi-connector-for-mqtt-sparkplug/page/1010371.html)も参照してください。

EMQXがSparkplugメッセージをどのように処理するかは、[Sparkplug B](../data-integration/sparkplug.md)を参照してください。PI ConnectorとAdapterの入力サポートの違いについては、[AVEVAのPI Connector for MQTTフォーマットガイダンス](https://pisystem.feedback.aveva.com/ideas/PICNCTRS-I-158)をご覧ください。
