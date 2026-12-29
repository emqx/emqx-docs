# バックアップとリストア

EMQX は分散ストレージスキーマを採用し、システムの高可用性を確保するためにクラスター転送機能も導入しています。

本ページでは、システム障害時のデータ損失を防ぐために、運用データおよび設定ファイルのバックアップ方法について説明します。

## 機能説明

EMQX はバックアップとリカバリを実現するために、データのインポートおよびエクスポート用の CLI コマンドを提供しています。EMQX 4.x のコマンドと似ていますが、エクスポートファイルの形式は 4.x と互換性がありません。

- EMQX 4.x では、EMQX の設定および組み込みデータベースに必要なすべてのデータを単一の JSON ファイルに保存していました。
- EMQX 5.x では、エクスポートされたデータが tar ファイル形式で圧縮されており、より効率的かつ構造化された形で大量のユーザーデータを扱うことが可能です。

CLI コマンドに加え、EMQX Enterprise では EMQX ダッシュボード上にデータのバックアップおよびリカバリページがあり、ここからデータのインポート・エクスポートが可能です。

EMQX がインポートおよびエクスポートでサポートするデータは以下の通りです。

- EMQX の[設定リライトファイル](./configuration/configuration.md#configuration-rewrite-file)の内容：
  - 認証および認可設定
  - ルール、コネクター、Sink/Source
  - リスナー、ゲートウェイ設定
  - その他の EMQX 設定
- 組み込みデータベース（Mnesia）データ
  - ダッシュボードユーザーおよび REST API キー
  - クライアント認証情報（組み込みデータベースのパスワード認証、強化認証）
  - PSK 認証データ
  - 認可ルール
  - ブラックリストデータ
  - 保持メッセージ
- EMQX データディレクトリ（`node.data_dir`）に保存された SSL/TLS 証明書
- EMQX データディレクトリに保存された認可用 `acl.conf` ファイル

::: warning 重要なお知らせ

- 組み込みデータベースの認証情報およびネームスペースに関連する認可ルールは、個別のネームスペース単位でのエクスポート・インポートはできません。これらのレコードをバックアップまたはリストアする場合は、グローバルバックアップを使用してください。グローバルバックアップはすべてのネームスペースのレコードをまとめて処理します。
- バックアップには EMQX データディレクトリに保存された SSL/TLS 証明書および `acl.conf` ファイルのみが含まれます。バックアップをインポートする前に、データディレクトリ外に保存された証明書や `acl.conf` ファイルは別途適切な場所にコピーしてください。

:::

::: tip バックアップファイルの詳細

- エクスポートされるファイル名の形式は `emqx-export-YYYY-MM-DD-HH-mm-ss.sss.tar.gz` で、エクスポート先ディレクトリは `<EMQX data directory>/backup` です。
- EMQX v5.7.1 以降、保持メッセージがストレージ方式として `ram`（メモリ）に設定されている場合でもバックアップされます。

:::

### エクスポート

データは稼働中の任意のクラスター ノードからエクスポート可能です。

EMQX 6.3.0 以降、エクスポートされたバックアップにはノードのセキュリティプロファイルが `META.hocon` に記録されます。EMQX はインポート時にこのメタデータを用いてプロファイルの互換性をチェックします。

### インポート

EMQX 6.3.4 以降、[ルールエンジン SSRF ポリシー](./cluster/security.md#mitigate-ssrf-with-rule-engine-policy-and-firewall-rules)（`rule_engine.ssrf`）をリストアする場合は、コアノードで `emqx ctl data import <backup-file>` を使用してポリシーを含むグローバルバックアップをインポートしてください。ダッシュボードや REST API 経由でグローバルバックアップをインポートすると、現在のポリシーは維持されます。

データをインポートするには、EMQX ノードが稼働中である必要があり、インポート操作が成功するために以下の条件を満たす必要があります。

- ダッシュボードまたは `POST /api/v5/data/import` 経由でデータをインポートする場合、クラスター内のすべての稼働ノードは同じメジャーおよびマイナーバージョンを使用している必要があります。パッチバージョンは異なっても構いません。ノードのバージョンがこの要件を満たさないか、ノードのバージョンが取得できない場合、EMQX はインポート開始前にリクエストを拒否し、HTTP `400` 応答で `BAD_REQUEST` エラーコードを返します。エラーメッセージには各ノードとその `major.minor` バージョンが一覧表示されます。バージョンが不明な場合は `unknown` と表示されます。再試行前に、EMQX がすべての稼働ノードのバージョンを取得でき、かつすべてのノードが同じメジャー・マイナーバージョンを使用していることを確認してください。
- [コアノード＋レプリカノード](../develop/cluster/mria-introduction.md) モードが有効な場合、データインポートはコアノードでのみ実行可能です。実際のインポート動作には影響ありません。データはコアノードとレプリカノードを含むすべてのクラスター ノードにレプリケートされます。コアノードで操作することで正しいデータインポートが保証されます。
- データファイルの名前は変更できません。

上記のいずれかの条件を満たさない場合、インポート処理は中断され、対応するエラーメッセージが表示されます。

データインポート中は、対象の EMQX クラスターに存在しないデータは挿入され、競合がある場合は更新されます。インポート処理は既存のデータを削除しません。

#### ネームスペース単位インポートの挙動

EMQX 6.3.0 以降、特定のネームスペースにバックアップをインポートする場合、そのネームスペースでサポートされている設定ルートのみが適用されます。バックアップ内のネームスペース設定にクラスター全体のルート（認証、認可、ExHook、リスナーなど）が含まれている場合、EMQX はそれらのルートをスキップし、グローバル設定には書き込みません。グローバルインポートではクラスター全体の設定が適用され続けます。

EMQX はスキップしたルートを一覧表示する `data_import_skipped_global_roots` 警告をログに記録し、サポートされているルートのインポートを継続します。これらのクラスター全体ルートのスキップはインポート全体の失敗にはなりません。CLI 経由のインポートではコマンド出力にスキップされたルートが表示されます。ダッシュボードや REST API 経由のインポートでは EMQX ログで警告を確認してください。

::: tip 特別な注意事項

まれに、既存データとインポートデータが互換性がない場合があります。例えば、EMQX クラスターが組み込みデータベース認証を使用し、ソルト位置を「サフィックス」に設定している一方で、インポートデータが同設定を「プレフィックス」にしている場合、インポート後に新設定が有効となり、従来作成された古いユーザー認証情報が機能しなくなります。

そのため、データをクリアせずに EMQX クラスターにデータをインポートする際は特に注意が必要です。

:::

<a id="security-profile-compatibility"></a>
<a id="セキュリティプロファイルの互換性"></a>

#### セキュリティプロファイルの互換性

[セキュリティプロファイル](access-control/security-profile.md)はノードのセキュリティ関連のデフォルト動作セットを選択します。EMQX は `legacy` と `hardened` のプロファイルを提供しています。EMQX 6.3.0 以降、インポート時にバックアップに記録されたセキュリティプロファイルのチェックを行います。バックアップファイルのアップロードはこのチェックやデータ復元を実行しません。

| バックアップのセキュリティプロファイル | 対象ノードのセキュリティプロファイル | デフォルトのインポート結果 |
| --- | --- | --- |
| `hardened` | `hardened` | 許可 |
| `legacy` | `hardened` | 明示的に不一致を許可しない限り拒否 |
| EMQX 6.3.0 より前に作成されたメタデータなしのバックアップ | `hardened` | `legacy` とみなされ、不一致を明示的に許可しない限り拒否 |
| 任意のプロファイル | `legacy` | 許可 |

この表はセキュリティプロファイルチェックのみを示しています。不一致を許可してもこのチェックのみがバイパスされ、その他のバックアップ互換性チェックは引き続き適用されます。

::: warning 重要なお知らせ

`legacy` で取得されたデータを `hardened` ノードにリストアすると、復元されたデプロイメントの動作が変わる可能性があります。

- `node.default_listener_address` が設定されていない対象ノードでは、ポートのみ設定された MQTT およびダッシュボード HTTP リスナーが全ネットワークインターフェースではなくループバックに解決されます。
- 空または完全に無効化された認証チェーンは全クライアントを拒否します（`legacy` では許可）。
- 復元されたダッシュボードアカウントがデフォルトパスワードを使用している場合、ログインできません。
- `legacy` が無視する認証・認可バックエンドの障害が操作拒否を引き起こします。

セキュリティプロファイルの違いについては、[セキュリティプロファイルの違い](access-control/security-profile.md)を確認の上、不一致を許可してください。

:::

<a id="manage-backup-files-in-dashboard"></a>

## ダッシュボードでのバックアップファイル管理

グローバル管理者は **Global** または特定の[ネームスペース](./multi-tenancy/namespace-overview.md)でバックアップファイルを管理できます。ネームスペース管理者は割り当てられたネームスペース内のバックアップファイルを管理およびダウンロードできますが、**Global** や他のネームスペースのバックアップファイルにはアクセスできません。

:::tip

- ダッシュボードによるバックアップとリカバリは EMQX Enterprise エディション v5.4.0 以降で利用可能です。
- CLI でエクスポートしたバックアップファイルもダッシュボードのバックアップとリカバリページで管理可能です。

:::

1. ダッシュボードにログインし、**System** -> **Backup & Restore** に移動します。

2. グローバル管理者の場合、ネームスペースセレクターから **Global** または特定のネームスペースを選択します。選択したスコープのバックアップファイル一覧が読み込まれます。ネームスペースを選択した場合は、一覧上部の通知で対象ネームスペースを確認してください。

   ネームスペース管理者はセレクターが表示されません。EMQX は割り当てられたネームスペースにバックアップ操作を制限します。

3. データをエクスポートするには **Create** をクリックします。グローバル管理者は **Global** ビューでのみバックアップを作成可能です。特定のネームスペースを選択している場合、**Create** は無効になります。ネームスペース管理者は割り当てられたネームスペースでバックアップを作成できます。

   バックアップファイル一覧には以下の情報が表示されます。

   - **File Name**: バックアップファイル名
   - **Node Name**: バックアップファイルが保存されているノード名。バックアップにそのノードのデータのみが含まれるわけではありません。
   - **Created At**: バックアップ作成日時
   - **File Size**: バックアップファイルサイズ

4. バックアップファイルを選択したスコープに追加するには **Upload** をクリックします。ファイルのアップロードはデータの復元を行いません。特定のネームスペースの場合、成功メッセージに対象ネームスペースが表示されます。アップロード成功後、ファイルがバックアップファイル一覧に表示されていることを確認してください。

5. バックアップファイルを管理するには、**Actions** 列の以下のボタンをクリックします。

   - **Download**: バックアップファイルをローカルデバイスにダウンロードします。EMQX 6.3.3 以降、管理者のみが管理対象スコープ内のバックアップファイルをダウンロード可能です。ビューアはバックアップファイル一覧の閲覧のみ可能です。
   - **Delete**: 選択したスコープからバックアップファイルを削除します。
   - **Restore**: 選択したスコープにバックアップファイルをインポートします。特定のネームスペースを選択している場合、復元確認ダイアログで対象ネームスペースを確認してください。**Allow Security Profile Mismatch** チェックボックスはデフォルトでオフです。[セキュリティプロファイルの互換性](#セキュリティプロファイルの互換性)のリスクを確認・了承した場合のみオンにしてください。復元成功後、成功メッセージに対象ネームスペースが表示されていることを確認してください。

特定ネームスペースビューでは、アップロード、ダウンロード、削除、復元操作はそのネームスペースに適用されます。グローバル管理者はこのビューでバックアップファイルの管理および復元が可能ですが、バックアップの作成はできません。

<a id="manage-backup-files-through-rest-api"></a>

### REST API でのバックアップファイル管理

グローバル管理者は以下のエンドポイントに対してオプションの `namespace` クエリパラメータを指定できます。

- `GET /api/v5/data/files`: バックアップファイル一覧取得
- `POST /api/v5/data/files`: バックアップファイルアップロード
- `GET /api/v5/data/files/{filename}`: バックアップファイルダウンロード
- `DELETE /api/v5/data/files/{filename}`: バックアップファイル削除
- `POST /api/v5/data/import`: バックアップファイルインポート

グローバル管理者が `namespace` を省略した場合、操作は **Global** のバックアップファイルに適用されます。ネームスペース管理者の場合、EMQX はパラメータを無視し、呼び出し元の割り当てネームスペースに操作を適用します。

`POST /api/v5/data/import` では、オプションのリクエストボディフィールド `allow_security_profile_mismatch` はデフォルトで `false` です。`legacy` プロファイルでエクスポートされたバックアップやセキュリティプロファイルメタデータなしのバックアップを `hardened` ノードに互換性リスクを了承の上でインポートする場合にのみ `true` に設定してください。例：

```json
{
  "filename": "emqx-export-2026-09-01-08-30-00.000.tar.gz",
  "allow_security_profile_mismatch": true
}
```

## CLI 例

以下はコマンドラインインターフェースを使ったデータのインポートおよびエクスポート例です。

1. データをエクスポートします。エクスポートファイルの名前形式は `emqx-export-YYYY-MM-DD-HH-mm-ss.sss.tar.gz` で、エクスポート先ディレクトリは `<EMQX data directory>/backup` です。

    ```bash
    $ ./emqx ctl data export
    Exporting data to "data/backup/emqx-export-2023-06-19-15-14-19.947.tar.gz"...
    Exporting cluster configuration...
    Exporting additional files from EMQX data_dir: "data"...
    Exporting built-in database...
    Exporting emqx_admin database table...
    Exporting emqx_authn_mnesia database table...
    Exporting emqx_enhanced_authn_scram_mnesia database table...
    Exporting emqx_app database table...
    Exporting emqx_acl database table...
    Exporting emqx_psk database table...
    Exporting emqx_banned database table...
    Data has been successfully exported to data/backup/emqx-export-2023-06-19-15-14-19.947.tar.gz.
    ```
2. データをインポートします。インポートするファイル名は絶対パスまたは相対パスで指定可能です。ファイルが `<EMQX data directory>/backup` ディレクトリ内にある場合は、パスなしのベース名でも指定できます。例：

    ```bash
    # 絶対パスでファイルをインポート
    $ ./emqx ctl data import /tmp/emqx-export-2023-06-19-15-14-19.947.tar.gz
    Importing data from "/tmp/emqx-export-2023-06-19-15-14-19.947.tar.gz"...
    Importing cluster configuration...
    Importing built-in database...
    Importing emqx_banned database table...
    Importing emqx_psk database table...
    Importing emqx_acl database table...
    Importing emqx_app database table...
    Importing emqx_enhanced_authn_scram_mnesia database table...
    Importing emqx_authn_mnesia database table...
    Importing emqx_admin database table...
    Data has been imported successfully.

    # EMQX ルートディレクトリからの相対パスでファイルをインポート
    $ ./emqx ctl data import ../../../tmp/emqx-export-2023-06-21-13-28-06.418.tar.gz
    Importing data from "../../../tmp/emqx-export-2023-06-21-13-28-06.418.tar.gz"...
    Importing cluster configuration...
    Importing built-in database...
    Importing emqx_enhanced_authn_scram_mnesia database table...
    Importing emqx_authn_mnesia database table...
    Importing emqx_admin database table...
    Importing emqx_acl database table...
    Importing emqx_banned database table...
    Importing emqx_psk database table...
    Importing emqx_app database table...
    Data has been imported successfully.

    # `<EMQX data directory>/backup` ディレクトリからファイルをインポート
    $ cp /tmp/emqx-export-2023-06-21-13-28-06.418.tar.gz /opt/emqx/data/backup/
    $ ./emqx ctl data import emqx-export-2023-06-21-13-28-06.418.tar.gz
    Importing data from "data/backup/emqx-export-2023-06-21-13-28-06.418.tar.gz"...
    Importing cluster configuration...
    Importing built-in database...
    Importing emqx_enhanced_authn_scram_mnesia database table...
    Importing emqx_authn_mnesia database table...
    Importing emqx_admin database table...
    Importing emqx_acl database table...
    Importing emqx_banned database table...
    Importing emqx_psk database table...
    Importing emqx_app database table...
    Data has been imported successfully.
    ```

   `legacy` プロファイルでエクスポートされたバックアップやセキュリティプロファイルメタデータなしのバックアップを `hardened` ノードに互換性リスクを了承の上でインポートする場合は、`--allow-security-profile-mismatch` オプションを付加してください。

   ```bash
   ./emqx ctl data import emqx-export-2026-09-01-08-30-00.000.tar.gz --allow-security-profile-mismatch
   ```
