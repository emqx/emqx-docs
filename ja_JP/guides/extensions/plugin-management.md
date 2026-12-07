# プラグイン管理

このページでは、EMQXにおけるプラグインのライフサイクルについて説明し、Dashboard、CLI、REST APIを使ったプラグインのインストール、設定、起動、停止、アンインストール、アップグレード方法を解説します。

## プラグインのライフサイクル

EMQXプラグインは主に以下の3つのライフサイクル状態を経ます。

- **Installed（インストール済み）**: プラグインのコードと設定が読み込まれているが、アプリケーションはまだ起動していない状態。
- **Started（起動済み）**: プラグインが稼働しており、EMQXと積極的に連携している状態。
- **Uninstalled（アンインストール済み）**: プラグインがシステムから完全に削除された状態。

### インストールプロセス

インストールの流れは以下の通りです。

1. プラグインパッケージ（`make rel`コマンドで作成されたtarball）をDashboard、API、またはCLI経由でアップロードします。詳細な手順は[プラグインのインストールと管理](#install-and-manage-plugins)をご覧ください。
2. プラグインパッケージはEMQXクラスターの各ノードに転送されます。
3. 各ノード上で以下を実行します：
   - tarballをEMQXルートディレクトリの`plugins`サブディレクトリに保存します（`plugins.install_dir`オプションで上書き可能）：`$EMQX_ROOT/plugins/my_emqx_plugin-1.0.0.tar.gz`
   - 同じディレクトリに展開します：`$EMQX_ROOT/plugins/my_emqx_plugin-1.0.0/`
   - 初期設定（メインプラグインのappからの`config.hocon`）を`$EMQX_DATA_DIR/plugins/my_emqx_plugin/config.hocon`にコピーします。
   - Avroスキーマがあれば読み込み、検証します。
   - プラグインコードをノードに読み込みますが、アプリケーションは起動しません。
   - EMQX設定の`plugins.states`に`disabled`として登録されます。

::: tip

プラグインの状態（`enable`フラグの`true`または`false`）のみがEMQX設定に保存されます。プラグインの完全な設定はノード上の`$EMQX_DATA_DIR/plugins/my_emqx_plugin/config.hocon`にあります。

:::

プラグインのインストールディレクトリを変更するには、`emqx.conf`で`plugins.install_dir`を設定するか、環境変数`EMQX_PLUGINS__INSTALL_DIR`を設定し、ノードを再起動してください。

ランタイム設定の更新でディレクトリ変更を試みた場合、更新を開始したノードはこれを拒否します。異なるディレクトリの複製設定更新を受け取ったノードは現在のディレクトリを維持し、警告をログに出力しつつ他のプラグイン設定を適用します。

### 設定

インストール後、プラグインの設定はDashboardまたはAPIを通じて更新できます。

- 新しい設定はAvroスキーマ（存在する場合）に対して検証されます。
- 更新はクラスター内の全ノードに配布されます。
- プラグインの`on_config_changed/2`コールバック関数が呼び出されます。プラグインが新しい設定を受け入れた場合、`$EMQX_DATA_DIR/plugins/my_emqx_plugin/config.hocon`に永続化されます。

::: tip

`on_config_changed/2`コールバック関数はアプリケーションが起動していなくても呼び出されます。

:::

::: tip

`on_config_changed/2`コールバック関数はEMQXクラスターの各ノードで呼び出されます。ローカルシステムの状態（例：ネットワークの可用性）に依存する設定検証は避けてください。ノード間で結果が不整合になる可能性があります。代わりに`on_health_check/1`を使用してランタイムチェックを行い、リソースが利用できない場合は不健康状態を報告してください。

:::

### 設定ファイルの場所

関連する設定ファイルの場所は2つあります。

- インストール済みプラグインパッケージ内のバンドルされたデフォルトファイル：
  - Docker環境：
    `/opt/emqx/plugins/my_emqx_plugin-1.0.0/my_emqx_plugin-1.0.0/priv/config.hocon`
  - deb/rpm環境：
    `/usr/lib/emqx/plugins/my_emqx_plugin-1.0.0/my_emqx_plugin-1.0.0/priv/config.hocon`

- DashboardやAPI経由で設定が保存された後、EMQXが管理する永続化されたプラグイン設定ファイル：
  - Docker環境：
    `/opt/emqx/data/plugins/my_emqx_plugin/config.hocon`
  - deb/rpm環境：
    `/var/lib/emqx/plugins/my_emqx_plugin/config.hocon`

`priv/config.hocon`はパッケージ化されたデフォルトテンプレートであり、
`data/plugins/.../config.hocon`はEMQXが設定変更を保存した後の永続化されたプラグイン設定ファイルです。

### 起動

プラグインはDashboard、API、CLIから手動で起動します。起動時には：

- プラグインのアプリケーションが起動します。
- EMQX設定の`plugins.states`に`enabled`として登録されます。

プラグインが起動中で情報が要求された場合、`on_health_check/1`コールバック関数が呼び出され、プラグインの状態を取得します。

### 停止

プラグインを停止すると：

- EMQXはプラグイン自身のアプリケーションを停止します。EMQXリリースに含まれるアプリケーションは稼働し続けます。
- EMQX設定の`plugins.states`に`disabled`として登録されます。

プラグインのアプリケーションは停止しますが、コードはノード上に残ります。停止中のプラグインでも設定変更は可能です。

### アンインストールプロセス

アンインストールの流れは以下の通りです。

1. プラグインを停止します（稼働中の場合）。
2. EMQXはノードからプラグインコードをアンロードします。EMQXリリースに含まれるアプリケーションは読み込み続けます。
3. ノードからパッケージファイルを削除します（設定ファイルは保持されます）。
4. EMQX設定の`plugins.states`からプラグインを登録解除します。

プラグインパッケージはDashboardまたはCLIからアンインストール可能です。詳細は[プラグインのインストールと管理](#install-and-manage-plugins)をご覧ください。

### クラスター参加時の挙動

EMQXノードがクラスターに参加する際、プラグインおよび設定は各ノードのローカルファイルシステムに存在するため、実際にインストール・設定されていない場合があります。

新規ノードは以下を行います：

- クラスター参加プロセスの一環としてグローバルなEMQX設定を取得します。
- EMQX設定からプラグインの状態（どのプラグインがインストールされているか、どれが有効か）を把握します。
- 他のノードからプラグインとその実際の設定を要求します。
- プラグインをインストールし、有効なものを起動します。

## プラグインのインストールと管理

EMQXはDashboard、CLI、APIを通じてプラグインパッケージのインストール、アンインストール、管理をサポートしています。

### Dashboard経由でのパッケージインストール

プラグインが既にビルドされ、`my_emqx_plugin-1.0.0.tar.gz`というtarballがあるとします。Dashboardから直接コンパイル済みプラグインパッケージをインストールする手順は以下の通りです。

::: tip 重要なセキュリティアップデート

セキュリティ上の理由から、EMQXはDashboard経由のプラグインインストールに明示的な許可を必要とします。

- インストール前に許可を与える必要があります。
- 許可状態は一時的で、インストール完了後に自動的に取り消されます。
- クラスター環境では、全ノードで許可を与える必要があります。

:::

1. CLIで以下のコマンドを実行し、プラグインインストールを明示的に許可します。

   ```bash
   emqx ctl plugins allow $NAME-$VSN
   ```

   - `{NAME}`: プラグイン名（例：`my_emqx_plugin`）
   - `{VSN}`: プラグインのバージョン（例：`1.0.0`）

   このコマンド実行後にDashboardからインストールを進められます。

2. EMQX Dashboardの **Management** -> **Plugins** に移動します。

3. **+ Install plugin** ボタンをクリックしてインストールページを開きます。

4. プラグインパッケージを選択またはドラッグしてDashboardにアップロードします。

   ![plugin-list-empty](./assets/plugin-install.png)

5. **Install** ボタンをクリックしてインストールを完了します。プラグイン一覧に新しいプラグインが表示されます。

   ![plugin-list-installed](./assets/plugin-list-installed.png)

これでプラグインの起動・停止や設定が可能です。Dashboardのプラグイン一覧ページの**Actions**列の**More**メニューから**Uninstall**ボタンをクリックするとアンインストールできます。

以前に許可したプラグインの許可を取り消すには、以下のいずれかを実行してください。

1. プラグインをアンインストールする（既にインストール済みの場合）。
2. 以下のコマンドで明示的に許可を取り消す。

```bash
emqx ctl plugins disallow $NAME-$VSN
```

### CLI経由でのパッケージインストール

プラグインが既にビルドされ、`my_emqx_plugin-1.0.0.tar.gz`があるとします。CLIから直接インストールする手順は以下の通りです。

1. EMQXノード上でtarballをEMQXプラグインディレクトリにコピーします。

   ```
   $ cp my_emqx_plugin-1.0.0.tar.gz $EMQX_HOME/plugins
   ```

2. プラグインをインストールします。

   ```
   $ emqx ctl plugins install my_emqx_plugin-1.0.0
   ```

3. プラグイン一覧を確認します。

   ```
   $ emqx ctl plugins list
   ```

4. プラグインを起動・停止します。

   ```
   $ emqx ctl plugins start my_emqx_plugin-1.0.0
   $ emqx ctl plugins stop my_emqx_plugin-1.0.0
   ```

5. プラグインをアンインストールします。

   ```
   $ emqx ctl plugins uninstall my_emqx_plugin-1.0.0
   ```

### API経由でのパッケージインストール

プラグインが既にビルドされ、`my_emqx_plugin-1.0.0.tar.gz`があるとします。APIを使ってインストールする手順は以下の通りです。

1. インストールを許可します。以下のコマンドを実行してください。

   ```
   emqx ctl plugins allow my_emqx_plugin-1.0.0
   ```

2. `curl`を使ってプラグインをインストールします。POSTリクエストをAPIに送信します。

   ```
   $ curl -u $KEY:$SECRET -X POST http://$EMQX_HOST:18083/api/v5/plugins/install -H "Content-Type: multipart/form-data" -F "plugin=@my_emqx_plugin-1.0.0.tar.gz"
   ```

3. プラグイン一覧を確認し、インストールが成功したかを検証します。

   ```
   $ curl -u $KEY:$SECRET http://$EMQX_HOST:18083/api/v5/plugins | jq
   ```

4. プラグインを起動・停止します。

   ```
   $ curl -s -u $KEY:$SECRET -X PUT "http://$EMQX_HOST:18083/api/v5/plugins/my_emqx_plugin-1.0.0/start"
   $ curl -s -u $KEY:$SECRET -X PUT "http://$EMQX_HOST:18083/api/v5/plugins/my_emqx_plugin-1.0.0/stop"
   ```

### EMQX起動前にプラグインを事前インストールする

EMQX起動時にプラグインをすぐに利用可能にしたい場合（例：カスタムDockerイメージのビルド時）、プラグインを事前に展開し、EMQXの設定を行うことができます。

以下はDockerfileの例ですが、deb/rpmやベアメタルなど他のデプロイ方法でも同様の手順が適用可能です。

1. プラグインtarballをコピーし、pluginsディレクトリに展開します。

   ```dockerfile
   COPY --chown=emqx:emqx my_emqx_plugin-1.0.0.tar.gz /opt/emqx/plugins/my_emqx_plugin-1.0.0.tar.gz

   RUN cd /opt/emqx/plugins && \
       mkdir -p my_emqx_plugin-1.0.0 && \
       tar zxf my_emqx_plugin-1.0.0.tar.gz -C my_emqx_plugin-1.0.0
   ```

2. EMQX設定にプラグインを登録し、起動時に自動的に開始されるようにします。EMQXのベース設定ファイルに以下を追記します。

   ```dockerfile
   RUN cat <<EOF >> /opt/emqx/etc/base.hocon
   plugins {
       states = [
           {
               name_vsn = "my_emqx_plugin-1.0.0"
               enable = true
           }
       ]
   }
   EOF
   ```

   `enable = true`で自動起動、`enable = false`でインストールのみ（起動しない）設定になります。

## プラグインのアップグレード

EMQXでは同一プラグインの複数バージョンを同時にインストールできません。

新しいバージョンをインストールするには：

- まず古いバージョンをアンインストールします。
- その後、新しいバージョンをインストールします。

プラグインの設定はインストール間で保持されます。

<!-- **注意**：（EMQXエンタープライズ）プラグインはホットアップグレード後に再インストールが必要です。 -->
