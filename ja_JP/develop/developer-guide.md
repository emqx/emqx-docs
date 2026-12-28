---
prev:
  text: 'Telemetry'
  link: '../guides/telemetry/telemetry'
---

# Developer Guides

Developer Guidesでは、クライアントをEMQXに接続し、MQTTメッセージを処理し、外部システムと統合し、高度な機能を利用する方法を解説しています。

- [クライアント接続](./clients/overview.md)では、接続タイプの選択、MQTT接続およびメッセージ配信のテスト、TLSおよび相互TLSの設定方法を説明します。

- [クライアントSDK](./connect-emqx/introduction.md)は、C、Java、Go、Python、JavaScriptで書かれたMQTTクライアントの接続例を提供します。

- **クライアントツールとアプリケーション**では、EMQXへの接続および[ curl](./connect-emqx/curl.md)、[Node-RED](./connect-emqx/node-red.md)、[Apache Airflow](./connect-emqx/apache-airflow.md)、[Apache NiFi](./connect-emqx/apache-nifi.md)、[PI Connector for MQTT](./connect-emqx/aveva-pi-system.md)を使ったMQTTデータの利用方法を解説します。

- **MQTTメッセージングの基本**では、[MQTTの基礎](./mqtt/basics.md)と[ワイルドカードを使った複数トピックのサブスクライブ方法](./mqtt/wildcard-subscriptions.md)を説明します。

- **ルールと変換**では、[ルールの仕組み](data-integration/rules.md)、[メッセージのフィルタリングと再パブリッシュ](data-integration/rule-get-started.md)、Flow Designer（EMQX Enterprise機能）を使った[データフローの視覚的作成](flow-designer/introduction.md)、および[データの検証と変換](data-integration/smart-data-hub.md)を解説します。また、[ルール管理](data-integration/manage-rules.md)、[配信と失敗処理](data-integration/delivery.md)、[Rule SQL](data-integration/rule-sql-syntax.md)についても説明します。

- [コネクター](data-integration/data-bridges.md#choose-an-integration)は、SinkおよびSourceコンポーネントを使って、EMQXをデータベース、メッセージキュー、クラウドサービスなどの外部システムに接続する方法を紹介します。

- [チュートリアル](./tutorial/tutorial.md)では、MQTTプログラミングや一般的なEMQX開発シナリオの実践的なガイドを提供します。

- [高度な機能](./advanced-features.md)では、サブスクリプションフィルター、メッセージキュー、MQTTストリーム、MQTT over WebSocket、MQTT over QUIC、クラスターリンク、多プロトコルゲートウェイ、クライアント属性を紹介します。

- [EMQX AI](./emqx-ai/overview.md)では、MQTTを使ったA2A、MCP、MCPブリッジ、SDK、リアルタイム音声・映像AIサービスなど、AI関連機能を紹介します。

- [ファイル転送](./file-transfer/introduction.md)では、MQTT経由でのファイルアップロードと検証、[ファイル転送の設定](./file-transfer/broker.md)、およびファイル転送クライアントの開発方法を説明します。

- [アーキテクチャ](./architecture-introduction.md)では、EMQXのクラスタリング、耐久ストレージ、インフライトウィンドウとメッセージキュー、メッセージ再送について解説します。

- [MQTTリファレンス](./mqtt-reference.md)では、MQTTプロトコルのバージョン、用語、機能、リースンコードのリファレンス情報を提供します。
