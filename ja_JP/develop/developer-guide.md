---
prev:
  text: 'テレメトリ'
  link: '../guides/telemetry/telemetry'
---

# 開発者ガイド

このガイドでは、クライアントを EMQX に接続し、MQTT メッセージを処理する方法を説明します。外部システムとの連携方法や、EMQX の高度な機能の活用方法も紹介します。

- [クライアント接続](./clients/overview.md)では、接続方式の選択、MQTT 接続とメッセージ配信のテスト、TLS と相互 TLS の設定を説明します。

- [Client SDK](./connect-emqx/introduction.md)では、C、Java、Go、Python、JavaScript の MQTT クライアントの接続例を紹介します。

- **クライアントツールとアプリケーション**では、[curl](./connect-emqx/curl.md)、[Node-RED](./connect-emqx/node-red.md)、[Apache Airflow](./connect-emqx/apache-airflow.md)、[Apache NiFi](./connect-emqx/apache-nifi.md)、[PI Connector for MQTT](./connect-emqx/aveva-pi-system.md) を使用した EMQX への接続と MQTT データの活用方法を説明します。

- **MQTT メッセージングの基礎**では、[MQTT の基本概念](./mqtt/basics.md)と[ワイルドカードによる複数トピックのサブスクライブ](./mqtt/wildcard-subscriptions.md)を説明します。

- **ルールと変換**では、[ルールの仕組み](data-integration/rules.md)、[メッセージのフィルタリングと再パブリッシュ](data-integration/rule-get-started.md)、Flow Designer（EMQX Enterprise の機能）を使用した[データフローの作成](flow-designer/introduction.md)、[データの検証と変換](data-integration/smart-data-hub.md)を説明します。また、[ルールの管理](data-integration/manage-rules.md)、[配信と障害処理](data-integration/delivery.md)、[ルール SQL](data-integration/rule-sql-syntax.md)についても説明します。

- [コネクター](data-integration/data-bridges.md#choose-an-integration)では、Sink と Source を使用して、データベース、メッセージキュー、クラウドサービスなどの外部システムに EMQX を接続できます。

- [実用的なチュートリアル](./tutorial/tutorial.md)では、MQTT プログラミングと一般的な EMQX 開発シナリオを紹介します。

- [高度な機能](./advanced-features.md)では、サブスクリプションフィルター、メッセージキュー、MQTT Streams、MQTT over WebSocket、MQTT over QUIC、クラスターリンク、マルチプロトコルゲートウェイ、クライアント属性を紹介します。

- [AI 連携](./emqx-ai/overview.md)では、LLM による MQTT メッセージの処理、A2A や MCP を使ったエージェントとデバイスツールの連携、リアルタイム音声アプリケーションの構築について説明します。

- [ファイル転送](./file-transfer/introduction.md)では、MQTTでファイルをアップロードして検証する方法、[ファイル転送の設定](./file-transfer/broker.md)、ファイル転送クライアントの開発方法を説明します。

- [Architecture](./architecture-introduction.md) は、EMQXのクラスタリング、耐久性ストレージ、インフライトウィンドウとメッセージキュー、メッセージ再送機能について解説します。

- [MQTT Reference](./mqtt-reference.md) は、MQTTプロトコルのバージョン、用語、機能、リースンコードのリファレンス情報を提供します。
