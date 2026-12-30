---
title: Gemini
---

<span id="quick-start-create-a-flow-using-gemini-node"></span><span id="クイックスタート-geminiノードを使ったflowの作成"></span><span id="scenario-description"></span><span id="シナリオの説明"></span>

# Gemini の分析結果をパブリッシャーに送信する

センサーデータを Gemini に送信し、MQTT パブリッシャーのクライアント ID を含むトピックに応答を再パブリッシュするフローを作成します。

Gemini ノードは Google の **OpenAI 互換 Chat Completions API** を使用します。この例では参考情報として助言を生成します。設備の保護には、同じ入力に対して常に同じ結果を返すルールと検証済みの制御ロジックを使用してください。

<span id="before-you-begin"></span>

## 前提条件

- インテグレーションを管理する権限を持つ EMQX ダッシュボードのアカウントを使用します。
- Gemini API キーと Google の [OpenAI 互換 API](https://ai.google.dev/gemini-api/docs/openai) に対応した利用可能なテキストモデルを用意します。
- プロバイダーの[モデルのライフサイクル](https://ai.google.dev/gemini-api/docs/deprecations)を確認します。フォームの過去のデフォルト値 `gemini-2.0-flash` が現在も利用できる保証はありません。
- EMQX から `generativelanguage.googleapis.com` への HTTPS 接続を許可します。テスト用の架空のデータを使用し、料金を考慮してください。
- パブリッシュ用の MQTT クライアントを**クライアント ID `docs-gemini-001`** で接続します。`devices/reading` へのパブリッシュと `devices/docs-gemini-001/reply` のサブスクライブを許可します。

ルーティングにはブローカーで実際に使用される `clientid` を使用します。ペイロードのフィールドや入力トピックの末尾のセグメントは使用しません。クライアント ID の上書きやテナントのプレフィックスはこの値に影響します。クライアント別のトピック名だけでは分離を強制できないため、[認可](../authorization/index.md)で応答トピックのサブスクライブを制限してください。

<span id="create-the-flow"></span><span id="flowの作成"></span>

## フローを作成する

**Integration → Flow Designer → Create Flow** を開き、**Messages → Data Processing → Gemini → Republish** の順に接続します。

1. **Messages** のトピックを `devices/reading` に設定します。入力トピックを完全一致で指定することで、出力先の `devices/.../reply` に一致するのを防ぎます。
2. **Data Processing** でフィールド `clientid` を選択し、変換は空欄のまま、エイリアスを `clientid` に設定します。これにより、モデルの応答とは別にルーティング用の値が保持されます。
3. **Gemini** を次のように設定します。

   | フィールド | 値 |
   |---|---|
   | Input | `payload` |
   | System Message | `Analyze the supplied vibration, temperature and pressure readings. If vibration > 8 and temperature > 80 in the same reading, report that both thresholds were exceeded. Return one short advisory sentence. Do not claim a confirmed fault or prescribe an automatic control action.` |
   | Model | 現在利用できる Chat Completions 対応のテキストモデル |
   | API Key | Gemini の API キー |
   | Base URL | `https://generativelanguage.googleapis.com/v1beta/openai/` |
   | Output Result Alias | `ai_reply` |

4. **Republish** のトピックを `devices/${clientid}/reply`、ペイロードを `${ai_reply}` に設定します。Retain は無効のままにします。
5. 各ノードを保存し、フローを `gemini_advisory` という名前で保存します。
6. **Integration** → **Rules** で対応するルールを開き、生成された SQL とアクションを確認します。`WHERE` 句がない場合は `WHERE ai_reply != ''` を追加します。すでにある場合は、既存の条件と `ai_reply != ''` を `AND` で結合します。ルールを保存し、フローを再読み込みします。

スクリーンショットはエディターの操作例です。表示されている値が異なる場合は、このガイドのトピック、エイリアス、モデル、テストデータを使用してください。

<img src="./assets/gemini_node_flow.png" alt="接続したフローのノード" width="2338" height="1232" style="height: auto;" />

<img src="./assets/gemini_node_rule_page.png" alt="Flow Designer が生成したルール" width="1967" height="1427" style="height: auto;" />

<span id="test-the-flow"></span><span id="flowのテスト"></span>

## パブリッシュしてルーティングを確認する

[MQTTX](https://mqttx.app/)、デバイス、またはダッシュボードの **Diagnostic Tools** → **WebSocket Client** を使用します。

パブリッシュする前に `devices/docs-gemini-001/reply` をサブスクライブします。ID が `docs-gemini-001` のクライアントから次の JSON を `devices/reading` にパブリッシュします。

```json
{"vibration":9.5,"temperature":85,"pressure":1.2}
```

**`devices/docs-gemini-001/reply`** に空でない助言が届き、2 つのしきい値を超えたことが正しく記述されているか確認します。表現は異なる場合があります。架空の測定値や根拠のない故障の断定を含む応答は受け入れないでください。

ルーティングを確認するには、クライアント ID `docs-gemini-002` で 2 台目のパブリッシャーを接続し、対応する応答トピックをサブスクライブして異なる測定値を送信します。応答先に 2 台目の ID が使用されていることを確認します。このテストの対象はルーティングで、アクセス制御の適用は確認できません。

エディターの **Start Test** で選択したメッセージの経路を確認できます。**Input Simulated Data** を使用する場合、実際のパブリッシャーの識別情報は自動的に引き継がれないため、サブスクライバーの応答トピックに合わせて `clientid` を明示的に設定してください。テストで実際のプロバイダーが呼び出され、出力がパブリッシュされる場合があります。編集モードを終了したら **Overview** でノードの統計情報を確認します。

<img src="./assets/gemini_node_test_result.png" alt="フローのテスト結果" width="2763" height="1697" style="height: auto;" />

<img src="./assets/gemini_node_statistics.png" alt="ノードの統計情報" width="1966" height="1770" style="height: auto;" />

## トラブルシューティングと後片付け

| 症状 | 確認事項 |
|---|---|
| 想定外のトピックに応答が届く | パブリッシャーの実際のクライアント ID、選択した `clientid` フィールド、Republish テンプレートを確認します。 |
| ダッシュボードで Gemini のモデル一覧を取得できない | ブラウザから Base URL 配下の `models` エンドポイントに接続できることを確認します。ダッシュボードはブラウザから直接一覧を取得します。推論リクエストは EMQX ノードが送信するため、ノードから Gemini への接続も別途確認してください。 |
| Gemini のリクエストが失敗する | `/v1beta/openai/` をベースに、Gemini キーと現在利用できるモデルを使用します。このアダプターではネイティブの `generateContent` URL は使用しません。 |
| 空文字列の除外後に応答がない | プロバイダーのエラー、クォータ、レート制限、モデルの提供状況、リクエストのタイムアウトを確認します。 |
| モデルの出力が用途に合わない | 使用前に検証します。一定の判定結果が必要な場合は SQL でしきい値を厳密に判定します。 |

テストを停止し、サンプルルールを無効化または削除します。Completion Profile とプロバイダーは他で使用されていない場合に限り削除します。[LLM 処理リファレンス](llm-processing-reference.md)を参照してください。
