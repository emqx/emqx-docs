# Usage FAQs

## What happens when my License expires?

EMQX Enterpriseユーザーの場合、ライセンスの有効期限が切れると、ノード起動時に有効期限切れを通知する警告が表示されます。ライセンスタイプによっては、追加の制限が適用されることがあります。

- **「スモール」顧客向けまたはトライアルライセンスの場合：** ライセンスで指定された接続数の上限に達していなくても、新規のMQTT接続は許可されません。既存の接続は切断されませんが、切断された場合は再接続できません。
- **「スモール」顧客向けまたはトライアル以外のライセンスの場合：** 総接続数が最大上限を超えない限り、新規MQTT接続は許可されます。

ご自身のライセンスタイプが不明な場合は、担当アカウントマネージャーにご確認ください。

## How do I update my License?

以下のコマンドでEMQX Enterpriseライセンスを更新できます。

```bash
./bin/emqx ctl

    license info             # ライセンス情報を表示
    license update <License> # ライセンス文字列で更新
```

また、ダッシュボードからもライセンスを更新可能です。ライセンスの申請方法やダッシュボードでの更新手順については、[Work with EMQX Enterprise License](./deploy/license.md)をご参照ください。

## Why can't I receive retained messages when using shared subscriptions?

MQTTプロトコルの仕様により、クライアントが共有サブスクリプションを使用している場合、サーバーはそのクライアントに対してリテインドメッセージを送信できません。

## Why do messages sometimes get lost when using shared subscriptions?

共有サブスクライバーの接続が切断されてもセッションがアクティブな場合、サーバーはそのサブスクライバーにメッセージを配信し続け、メッセージはセッション内に一時的に保存されます。そのため、他のアクティブな共有サブスクライバーはすべてのメッセージを消費していないように見えることがあります。また、共有サブスクライバーが再接続時に新しいセッションを作成すると、古いセッションにキャッシュされたメッセージは永久に失われます。

上記の状況が存在しないにもかかわらずメッセージロスが発生する場合は、[Log Trace](../guides/observability/tracer.md)を使用して詳細調査を行ってください。

## How to troubleshoot the cause of SSL/TLS connection failure?

通常、SSL/TLS接続のハンドシェイクが失敗すると、EMQXは[ログ](../guides/observability/log.md)に失敗理由を出力します。以下はログに現れる一般的なキーワードとその意味です。

- certificate_expired

   `certificate_expired`がログに現れた場合、証明書の有効期限が切れているため、速やかに更新してください。

- no_suitable_cipher

   `no_suitable_cipher`がログに現れた場合、ハンドシェイク中に適切な暗号スイートが見つからなかったことを示します。証明書の種類と暗号スイートの不一致や、サーバーとクライアント双方でサポートされる暗号スイートがないことなどが原因です。

- handshake_failure

   `handshake_failure`がログに現れた場合、原因は多岐にわたります。クライアントが報告するエラーと合わせて分析してください。例えば、クライアントが接続先サーバーのアドレスとサーバー証明書のドメイン名が一致しない場合などがあります。

- unknown_ca

   `unknown_ca`がログに現れた場合、証明書検証に失敗しています。中間CA証明書の省略、ルートCA証明書の未指定、誤ったルートCA証明書の指定などが一般的な原因です。相互認証の場合、ログの他の情報からサーバーまたはクライアントの証明書設定の誤りを判断できます。

   サーバー証明書に問題がある場合、エラーログは通常以下のようになります。

   ```
   {ssl_error,{tls_alert,{unknown_ca,"TLS server: In state certify received CLIENT ALERT: Fatal - Unknown CA\n"}}}
   ```

   `CLIENT ALERT`はクライアントからの警告メッセージであり、サーバー証明書がクライアントの検証に失敗したことを示します。

   クライアント証明書に問題がある場合、エラーログは通常以下のようになります。

   ```
   {ssl_error,{tls_alert,{unknown_ca,"TLS server: In state certify at ssl_handshake.erl:1887 generated SERVER ALERT: Fatal - Unknown CA\n"}}}
   ```

   `SERVER ALERT`はサーバーがクライアント証明書の認証に失敗し、クライアントに警告メッセージを送信したことを示します。

- protocol_version

   `protocol_version`がログに現れた場合、クライアントとサーバーのTLSプロトコルバージョンが一致していません。

## How to troubleshoot abnormal disconnections on MQTT clients?

Shellで`emqx ctl listeners`を実行すると、各リスナーの切断統計情報が返されます。切断理由や切断回数が含まれます。例：

```
$ . /bin/emqx ctl listeners
tcp:default
  listen_on : 0.0.0.0:1883
  acceptors : 16
  proxy_protocol : false
  running : true
  current_conn : 9
  max_conns : infinity
  shutdown_count : [{keepalive_timeout,1},{idle_timeout,2}]
```

一般的な切断理由は以下の通りです。

- `keepalive_timeout`: クライアントのハートビートがタイムアウトし、EMQXが接続を切断。
- `tcp_closed`: クライアントがDISCONNECTパケットを送信せずにTCP接続を直接閉じた。
- `frame_too_large`: クライアントから送信されたパケットサイズが最大制限を超え、EMQXが接続を切断。
- `connect_packet_too_large`: クライアントのCONNECTパケットが`mqtt.max_connect_packet_size`を超えたため、EMQXが接続を切断。
- `protocol_error`: クライアントの不正な動作（例：同一接続内で複数のCONNECTパケット送信）によりEMQXが接続を切断。
- `idle_timeout`: TCP接続確立後15秒以内にクライアントからCONNECTパケットが届かなかったため、EMQXが接続を切断。

また、[Log Trace](../guides/observability/tracer.md)を使って、指定したクライアントID、IP、トピックに関連するすべてのログを追跡し、切断原因を分析できます。

## When I was executing the stress test, the connection number and throughput were lower than expected. How can I tune the system to make full use of it?

ストレステスト実行時は、必要なハードウェアリソースの確保に加え、OSやErlang VMのチューニングが必要です。代表的なチューニング項目は、ファイルハンドルのグローバル制限およびユーザー制限、TCPバックログやバッファ、Erlang VMのプロセス数制限などです。クライアント側も、すべてのサブスクライブやパブリッシュを処理できる能力とリソースを持つよう調整が必要です。

ユースケースによって最適なチューニングは異なります。一般的なチューニング方法は[Performance Tuning](../guides/performance/tune.md)をご参照ください。

## When I encounter problems related to client connection, publishing, and subscription, such as failure to connect, abnormal disconnection, etc., how should I troubleshoot?

EMQXのデバッグログにはすべての動作や現象が記録されています。デバッグログを確認することで、クライアントがいつ接続を開始したか、接続時のパラメータ、接続の成功・拒否の有無および理由などを把握できます。ただし、デバッグモードの詳細ログはリソースを多く消費し、個別のクライアントやトピックの解析が困難になる場合があります。

この問題に対処するため、EMQXは[Log Trace](../guides/observability/tracer.md)機能を提供しています。トレース対象のクライアントやトピックを指定すると、それらに関連するすべてのデバッグログを指定ログファイルに出力します。これにより自己解析やコミュニティへの問い合わせが容易になります。

なお、ネットワーク障害などでクライアントがEMQXに接続できない場合、EMQXはメッセージを受信しないため、ログトレースは役に立ちません。このような場合は、ファイアウォールやセキュリティグループによるポート閉鎖などのネットワーク設定問題が多く、クラウド環境でのEMQXデプロイ時に特に発生しやすいです。したがって、ログトレースに加え、ポートの占有状況、リスニング状態、ネットワーク設定の確認も行ってください。

## Why are there client IDs like "CENSYS" or other unfamiliar clients?

CENSYSはIPv4アドレス空間を定期的にスキャンし、HTTP、SSH、MQTTなどのデフォルトポートを調査するインターネットスキャンおよび偵察ツールです。そのため、MQTTブローカーに「CENSYS」などのクライアントIDや見慣れないクライアントが接続している場合、セキュリティ保護レベルが比較的低いことを示しています。以下の対策を検討してください。

1. EMQXのHTTP APIアクセス権限検証に使われるAppIDやAppSecretなどのデフォルト設定を避ける。
2. パスワード認証やJWT認証などの認証機構を有効にし、IPアドレスだけでログインできる状態を防ぐ。
3. TLS相互認証を有効にし、有効な証明書を持つクライアントのみアクセス可能にする。
4. 適切な認可機構を有効にし、権限のないデバイスによる機密データアクセスを制限する。
5. 不要なポートは可能な限りファイアウォールで閉じる。

## How to reset the Dashboard login password if I forget it?

ダッシュボードの初期ユーザー名とパスワードはそれぞれ`admin`と`public`です。セキュリティ上の理由から、初回ログイン時にパスワード変更が強制されます。以前設定したパスワードを忘れた場合は、以下のコマンドで旧パスワードを入力せずに新しいパスワードを設定できます。

```bash
./bin/emqx ctl admins passwd <Username> <Password>
```

## Why does EMQX memory usage stay high after a load spike?

接続数やメッセージ数、キューイングされた処理が急増した後、負荷が収まってもOSが報告するEMQXのメモリ使用量が高いままになることがあります。これは通常、メモリリークではありません。

EMQXはErlang VM上で動作しており、独自のアロケータでメモリ管理を行っています。アロケータはOSからキャリアと呼ばれる大きなメモリ領域を取得し、プロセス、メッセージ、バイナリ、ETSテーブル用に分割します。EMQXがデータを解放しても、対応するメモリブロックはアロケータに返され、OSには返却されません。キャリア内のすべてのブロックが空いている場合のみ、キャリアはOSに返却されます。リテインドメッセージやセッションデータなどの長寿命データが少量でも存在すると、ほぼ空のキャリア内のブロックを占有し、キャリアの返却を妨げます。

アロケータはこの空き領域を再利用できるため、次回の類似負荷時にはOSからのメモリ要求が減る場合があります。OSレベルのメモリ計測はこのアロケータ保持の空き領域も含みますが、計測範囲は異なります。

- プロセスのRSSはEMQXプロセスの常駐メモリを測定します。
- コンテナメモリ使用量はEMQXのメモリとコンテナのcgroupに課せられた他のメモリを含みます。
- ダッシュボードや`emqx_vm_used_memory` Prometheusメトリクスに表示されるノードメモリは、ノードまたはコンテナのシステムメモリであり、EMQXプロセスのみではありません。

### How to tell retained memory from a leak

Erlang VMのアロケータが予約しているメモリとErlangデータが占有しているメモリを比較します。各コマンドはバイト単位の値を返します。

```bash
./bin/emqx eval 'recon_alloc:memory(allocated).'
./bin/emqx eval 'recon_alloc:memory(used).'
```

使用中のメモリの内訳（プロセス、バイナリ、ETSテーブルなど）を確認するには、`./bin/emqx ctl vm memory`を実行してください。

- `allocated`が`used`より大幅に大きく、`used`が安定または減少傾向なら、差分はアロケータが保持する空き領域であり、リークではありません。
- `used`が負荷安定時に増加し続ける場合、データが蓄積しています。例えば、遅いサブスクライバーが長いメッセージキューを作ったり、切断されたクライアントのセッションが溜まったりしています。さらなる調査や[技術サポート](./support/technical-support.md)への問い合わせを検討してください。

### How to release the memory

メモリを解放する必要はありません。アロケータが再利用します。OSが報告するメモリ使用量を減らしたい場合は、ノードを再起動してください。クラスター環境では、ノードを1台ずつ順番に再起動することを推奨します。
