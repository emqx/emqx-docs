# プラグインの管理

このページでは、EMQXプラグインのデプロイおよび管理方法について説明します。プラグインは、ダッシュボード、CLI、REST APIを通じてクラスター全体で管理できるほか、事前にデプロイされたプラグインを個別のノードにピン留めすることも可能です。

EMQXは以下のプラグイン管理モードをサポートしています：

- **クラスター管理プラグイン**：EMQXはプラグインパッケージと設定をクラスターのノードに配布し、その有効状態を`plugins.states`に記録します。
- **ノードピン留めプラグイン**：EMQX 6.0.5以降、ノードは`node.pinned_plugins`に名前とバージョンを記載することで、クラスターのプラグイン設定とは独立して事前にデプロイされたプラグインを単独で実行できます。

## プラグインのライフサイクル

クラスター管理プラグインは主に以下の3つのライフサイクル状態を経ます：

- **インストール済み**：プラグインのコードと設定がロードされているが、アプリケーションはまだ起動していない状態。
- **起動済み**：プラグインが実行中で、EMQXと積極的に連携している状態。
- **アンインストール済み**：プラグインがシステムから完全に削除された状態。

### インストールプロセス

インストールの流れは以下の通りです：

1. プラグインパッケージ（`make rel`コマンドで作成されたtarball）をダッシュボード、API、またはCLI経由でアップロードします。詳細なインストール手順は[Install and Manage Plugins](#install-and-manage-plugins)を参照してください。
2. プラグインパッケージがEMQXクラスターの各ノードに転送されます。
3. 各ノード上で：
   - tarballはEMQXルートディレクトリの`plugins`サブディレクトリに保存されます（`plugins.install_dir`オプションで上書き可能）：`$EMQX_ROOT/plugins/my_emqx_plugin-1.0.0.tar.gz`
   - 同じディレクトリに展開されます：`$EMQX_ROOT/plugins/my_emqx_plugin-1.0.0/`
   - 初期設定（メインプラグインのappからの`config.hocon`）が`$EMQX_DATA_DIR/plugins/my_emqx_plugin/config.hocon`にコピーされます。
   - Avroスキーマが存在すればロードされ、検証に使用されます。
   - プラグインコードがノードにロードされますが、アプリケーションは起動されません。
   - プラグインはEMQX設定の`plugins.states`に`disabled`として登録されます。

::: tip

クラスター管理プラグインの場合、EMQX設定にはプラグインの状態（`enable`フラグの`true`または`false`）のみが保存されます。完全なプラグイン設定は各ノードの`$EMQX_DATA_DIR/plugins/my_emqx_plugin/config.hocon`ファイルにあります。

:::

### 設定

インストール後、プラグイン設定はダッシュボードまたはAPI経由で更新できます：

- 新しい設定はAvroスキーマ（存在する場合）に基づき検証されます。
- 更新は同じバージョンのプラグインを報告するノードに配布されます。
- プラグインの`on_config_changed/2`コールバック関数が呼び出されます。プラグインが新しい設定を受け入れた場合、`$EMQX_DATA_DIR/plugins/my_emqx_plugin/config.hocon`に永続化されます。

::: tip

`on_config_changed/2`コールバック関数はアプリケーションが起動していなくても呼び出されます。

:::

::: tip

`on_config_changed/2`コールバックは設定更新を受け取った各ノードで実行されます。ローカルシステム状態（例：ネットワークの可用性）に依存する設定検証は避けてください。ノード間で結果が不整合になる恐れがあります。代わりに`on_health_check/1`を使用してランタイムチェックを行い、リソースが利用できない場合は不健康状態を報告してください。

:::

### 設定ファイルの場所

関連する設定ファイルの場所は2つあります：

- インストール済みプラグインパッケージ内のバンドルされたデフォルトファイル：
  - Docker：
    `/opt/emqx/plugins/my_emqx_plugin-1.0.0/my_emqx_plugin-1.0.0/priv/config.hocon`
  - deb/rpm：
    `/usr/lib/emqx/plugins/my_emqx_plugin-1.0.0/my_emqx_plugin-1.0.0/priv/config.hocon`

- ダッシュボードやAPI経由で設定が保存された後にEMQXが管理する永続化されたプラグイン設定ファイル：
  - Docker：
    `/opt/emqx/data/plugins/my_emqx_plugin/config.hocon`
  - deb/rpm：
    `/var/lib/emqx/plugins/my_emqx_plugin/config.hocon`

`priv/config.hocon`はパッケージに含まれるデフォルトテンプレートです。  
`data/plugins/.../config.hocon`はEMQXがプラグイン設定変更を保存した後に使用する永続化設定ファイルの場所です。

### 起動

プラグインはダッシュボード、API、またはCLIから手動で起動します。起動時には：

- プラグインのアプリケーションが起動されます。
- プラグインはEMQX設定の`plugins.states`に`enabled`として登録されます。

プラグインが起動している状態で情報が要求されると、`on_health_check/1`コールバック関数が呼び出され、プラグインの状態が取得されます。

### 停止

プラグインを停止すると：

- プラグインのアプリケーションが停止されます。
- プラグインはEMQX設定の`plugins.states`に`disabled`として登録されます。

プラグインのアプリケーションは停止されますが、コードはノードにロードされたままです。停止したプラグインでも設定は可能です。

### アンインストールプロセス

アンインストールの流れは以下の通りです：

1. プラグインを停止します（実行中の場合）。
2. プラグインのコードをノードからアンロードします。
3. ノードからパッケージファイルを削除します（設定ファイルは保持されます）。
4. プラグインはEMQX設定の`plugins.states`から登録解除されます。

プラグインパッケージのアンインストールはダッシュボードまたはCLIから行えます。詳細は[Install and Manage Plugins](#install-and-manage-plugins)を参照してください。

### クラスター参加時の挙動

EMQXノードがクラスターに参加するとき、プラグインや設定はノードのローカルファイルシステムに存在するため、必ずしもインストール済みとは限りません。

新規ノードは以下の処理を行います：

- クラスター参加プロセスの一環としてグローバルなEMQX設定を取得します。
- 設定からプラグインの状態（どのプラグインがインストールされ有効か）を把握します。
- 他のノードからプラグインとその実際の設定を要求します。
- プラグインをインストールし、有効なものを起動します。

## プラグインのインストールと管理

EMQXは、EMQX起動前にノードピン留めプラグインを事前デプロイする方法と、ダッシュボード、CLI、APIを通じてクラスター管理プラグインをインストール・管理する方法をサポートしています。

### ノードピン留めプラグインの事前デプロイ

EMQX 6.0.5以降、事前にデプロイされたプラグインを個別ノードにピン留めできます。このモードは、プラグインがコンテナイメージやノード固有のデプロイメントアーティファクトに組み込まれている場合に有用です。

1. プラグインパッケージを`<plugins.install_dir>`に展開します。EMQX起動前に、展開されたファイルは`<plugins.install_dir>/<name-vsn>`に配置され、そのディレクトリ直下に`release.json`が存在する必要があります。例：

   ```dockerfile
   COPY --chown=emqx:emqx my_emqx_plugin-1.0.0.tar.gz /tmp/my_emqx_plugin-1.0.0.tar.gz

   RUN mkdir -p /opt/emqx/plugins/my_emqx_plugin-1.0.0 && \
       tar zxf /tmp/my_emqx_plugin-1.0.0.tar.gz \
       -C /opt/emqx/plugins/my_emqx_plugin-1.0.0
   ```

2. 読み取り専用の`node.pinned_plugins`設定にプラグイン名とバージョンを追加します。コンテナイメージの場合は対応する環境変数を設定します：

   ```dockerfile
   ENV EMQX_NODE__PINNED_PLUGINS="my_emqx_plugin-1.0.0"
   ```

   他のデプロイ方法では`emqx.conf`に以下のように設定します：

   ```hocon
   node.pinned_plugins = ["my_emqx_plugin-1.0.0"]
   ```

   複数のプラグインをリスト化可能です。各エントリは有効な`<name-vsn>`識別子でなければならず、同じプラグイン名の異なるバージョンを同時にリストに含めることはできません。EMQXは`node.pinned_plugins`に設定された順序でプラグインを起動し、その後に`plugins.states`のプラグインを起動します。リストを変更するにはノード設定を更新し、ノードを再起動してください。クラスター参加、API呼び出し、設定インポートではこの設定を変更できません。

ノードピン留めプラグインの動作は以下の通りです：

- EMQXは展開済みディレクトリから直接プラグインを実行します。クラスター参加時にプラグインパッケージを配布したり、設定をノード間で同期したりしません。
- プラグインは常に有効であり、`plugins.states`のエントリ、`emqx ctl plugins allow`の権限、インストールコマンドを必要としません。同じプラグイン名の`plugins.states`のエントリはバージョンに関わらず制御しません。
- EMQXはパッケージの`priv/config.hocon`から初期設定を構築し、存在すれば`etc/plugins/<name>.hocon`を深くマージします。ダッシュボードやAPIで設定を保存すると、EMQXは`data/plugins/<name>/config.hocon`を完全な設定として使用します。設定変更は同じプラグインバージョンを報告するノードにのみ適用されます。
- `emqx ctl plugins start|stop|restart <name-vsn>`コマンドでピン留めノード上のプラグインを管理できます。CLIで停止したノードピン留めプラグインは、ノードの再起動やクラスター参加などで全プラグインが再起動されるまで停止状態のままです。
- ダッシュボードとREST APIはプラグイン設定の更新は可能ですが、ピン留めインスタンスのライフサイクル管理はできません。ライフサイクル操作は以下の場合にHTTP `409`エラーと`PLUGIN_PINNED`エラーコードを返します：
  - リクエストを処理するノードが`node.pinned_plugins`に同名プラグインを持つ場合。
  - リクエストされたプラグインバージョンを報告する全ノードがそのバージョンをノードピン留めプラグインとして設定している場合。

  同じプラグインバージョンをクラスター管理プラグインとして実行しているノードがある場合、そのノード経由で開始されるクラスター全体操作はクラスター管理インスタンスのみに影響します。
- プラグインディレクトリが存在しないか、プラグインの起動に失敗すると、EMQXは`pinned_plugin_unavailable:<name-vsn>`アラームを発生させ、ノードの起動を継続します。後の起動成功でアラームは解除されます。

### ダッシュボード経由でのパッケージインストール

既にビルド済みのプラグインパッケージ`my_emqx_plugin-1.0.0.tar.gz`がある場合、ダッシュボードから直接インストールする手順は以下の通りです：

::: tip 重要なセキュリティアップデート

セキュリティ上の理由から、EMQXはダッシュボード経由でのプラグインインストールに明示的な許可を必要とするようになりました。

- インストール開始前に許可が必要です。
- 許可状態は一時的で、インストール完了後に自動的に取り消されます。
- クラスター環境では、全ノードで許可を与える必要があります。

:::

1. CLIで以下のコマンドを実行し、プラグインインストールを明示的に許可します：

   ```bash
   emqx ctl plugins allow $NAME-$VSN
   ```

   - `{NAME}`：プラグイン名（例：`my_emqx_plugin`）
   - `{VSN}`：プラグインのバージョン（例：`1.0.0`）

   このコマンド実行後、ダッシュボードからインストールを進められます。

2. EMQXダッシュボードの **Management** -> **Plugins** に移動します。

3. **+ Install plugin** ボタンをクリックしてインストールページを開きます。

4. プラグインパッケージを選択またはドラッグしてアップロードします。

   ![plugin-list-empty](./assets/plugin-install.png)

5. **Install** ボタンをクリックしてインストールを完了します。プラグイン一覧に新しいプラグインが表示されます。

   ![plugin-list-installed](./assets/plugin-list-installed.png)

これでプラグインの起動・停止や設定が可能です。  
プラグインをアンインストールするには、プラグイン一覧ページの**Actions**列の**More**メニューから**Uninstall**ボタンをクリックしてください。

以前に許可したプラグインの許可を取り消すには、以下のいずれかを行います：

1. プラグインをアンインストールする（既にインストール済みの場合）。
2. 以下のコマンドで明示的に許可を取り消す：

```bash
emqx ctl plugins disallow $NAME-$VSN
```

### CLI経由でのパッケージインストール

既にビルド済みのプラグインパッケージ`my_emqx_plugin-1.0.0.tar.gz`がある場合、CLIから直接インストールする手順は以下の通りです：

1. EMQXノード上で、tarballをEMQXプラグインディレクトリにコピーします：

   ```
   $ cp my_emqx_plugin-1.0.0.tar.gz $EMQX_HOME/plugins
   ```

2. プラグインをインストールします：

   ```
   $ emqx ctl plugins install my_emqx_plugin-1.0.0
   ```

   クラスター内の全稼働ノードにインストールする場合は`--cluster`フラグを追加します：

   ```
   $ emqx ctl plugins install my_emqx_plugin-1.0.0 --cluster
   ```

3. プラグイン一覧を確認します：

   ```
   $ emqx ctl plugins list
   ```

4. プラグインの起動・停止を行います：

   ```
   $ emqx ctl plugins start my_emqx_plugin-1.0.0
   $ emqx ctl plugins stop my_emqx_plugin-1.0.0
   ```

5. プラグインをアンインストールします：

   ```
   $ emqx ctl plugins uninstall my_emqx_plugin-1.0.0
   ```

### API経由でのパッケージインストール

既にビルド済みのプラグインパッケージ`my_emqx_plugin-1.0.0.tar.gz`がある場合、APIを使ってインストールする手順は以下の通りです：

1. インストールを許可します。以下のコマンドを実行してプラグインインストールを有効にします：

   ```
   emqx ctl plugins allow my_emqx_plugin-1.0.0
   ```

2. APIにPOSTリクエストを送信してプラグインをインストールします：

   ```
   $ curl -u $KEY:$SECRET -X POST http://$EMQX_HOST:18083/api/v5/plugins/install -H "Content-Type: multipart/form-data" -F "plugin=@my_emqx_plugin-1.0.0.tar.gz"
   ```

3. プラグイン一覧を確認してインストールが成功したか検証します：

   ```
   $ curl -u $KEY:$SECRET http://$EMQX_HOST:18083/api/v5/plugins | jq
   ```

4. プラグインの起動・停止を行います：

   ```
   $ curl -s -u $KEY:$SECRET -X PUT "http://$EMQX_HOST:18083/api/v5/plugins/my_emqx_plugin-1.0.0/start"
   $ curl -s -u $KEY:$SECRET -X PUT "http://$EMQX_HOST:18083/api/v5/plugins/my_emqx_plugin-1.0.0/stop"
   ```

## プラグインのアップグレード

クラスター管理プラグインをアップグレードするには：

- まず旧バージョンをアンインストールします。
- 次に新バージョンをインストールします。

プラグイン設定はインストール間で保持されます。

EMQX 6.0.5以降、クラスター内の異なるノードで同じプラグインの異なるバージョンをピン留め可能です。ノードが`node.pinned_plugins`にプラグインバージョンをリストしている場合、EMQXはそのピン留めバージョンのみを実行し、同じプラグインのすべてのバージョンに対する`plugins.states`のエントリは無視します。プラグイン開発者は、これらのバージョンが共有データベーステーブル、ノード間RPC、プラグイン設定フォーマットに関して互換性を保つように注意する必要があります。

<!-- **Note**: (EMQX enterprise) Plugins need to be reinstalled after hot upgrades. -->
