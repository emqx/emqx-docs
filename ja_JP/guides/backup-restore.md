# バックアップとリストア

EMQXは分散ストレージスキーマを採用し、システムの高可用性を確保するためにクラスター転送機能も導入しています。

本ページでは、システム障害発生時のデータ損失を防ぐために、運用データおよび設定ファイルのバックアップ方法について説明します。

## 機能説明

EMQXはバックアップとリカバリを実現するために、データのインポートおよびエクスポート用のCLIコマンドを提供しています。EMQX 4.xのコマンドに似ていますが、エクスポートファイル形式は4.xとは互換性がありません。

- EMQX 4.xでは、EMQXの設定および組み込みデータベースに必要なすべてのデータを単一のJSONファイルで保存していました。
- EMQX 5.xでは、エクスポートされたデータはtarファイル形式で圧縮され、大量のユーザーデータをより効率的かつ構造的に扱うことが可能です。

CLIコマンドに加え、EMQX EnterpriseではEMQXダッシュボード内にデータバックアップとリカバリのページがあり、ここからデータのインポートおよびエクスポートが可能です。

EMQXがインポートおよびエクスポートをサポートするデータは以下の通りです。

- EMQXの[設定書き換えファイル](./configuration/configuration.md#configuration-rewrite-file)の内容：
  - 認証および認可設定
  - ルール、コネクター、Sink/Source
  - リスナー、ゲートウェイ設定
  - その他のEMQX設定
- 組み込みデータベース（Mnesia）データ
  - ダッシュボードユーザーおよびREST APIキー
  - クライアント認証資格情報（組み込みデータベースのパスワード認証、強化認証）
  - PSK認証データ
  - 認可ルール
  - ブラックリストデータ
  - 保持メッセージ
- EMQXデータディレクトリ（`node.data_dir`）に保存されているSSL/TLS証明書
- EMQXデータディレクトリに保存されている認可用の`acl.conf`ファイル

::: warning 重要なお知らせ

- 組み込みデータベースの認証資格情報およびNamespaceに関連する認可ルールは、個別のNamespace単位でのエクスポートやインポートはできません。これらのレコードをバックアップまたはリストアするには、グローバルバックアップを使用してください。グローバルバックアップはすべてのNamespaceのレコードをまとめて処理します。
- バックアップにはEMQXデータディレクトリに保存されているSSL/TLS証明書および`acl.conf`ファイルのみが含まれます。バックアップをインポートする前に、データディレクトリ外に保存されている証明書や`acl.conf`ファイルは別途適切な場所にコピーしてください。

:::

::: tip バックアップファイルの詳細

- エクスポートされるファイル名の形式は`emqx-export-YYYY-MM-DD-HH-mm-ss.sss.tar.gz`で、エクスポート先ディレクトリは`<EMQX data directory>/backup`です。
- EMQX v5.7.1以降、保持メッセージのストレージ方式が`ram`（メモリ）に設定されている場合でもバックアップされます。

:::

### エクスポート

データは稼働中の任意のクラスターのノードからエクスポート可能です。

EMQX 6.3.0以降、エクスポートされたバックアップには`META.hocon`にノードのセキュリティプロファイルが記録されます。EMQXはこのメタデータを使用して、バックアップインポート時にプロファイルの互換性をチェックします。

### インポート

[ルールエンジンのSSRFポリシー](./cluster/security.md#mitigate-ssrf-with-rule-engine-policy-and-firewall-rules)（`rule_engine.ssrf`）をリストアするには、コアノードで`emqx ctl data import <backup-file>`を使用してポリシーを含むグローバルバックアップをインポートしてください。ダッシュボードやREST API経由でグローバルバックアップをインポートすると、現在のポリシーは保持されます。

データをインポートするには、EMQXノードが稼働中である必要があり、インポート操作が成功するために以下の条件を満たす必要があります。

- ダッシュボードまたは`POST /api/v5/data/import`経由でインポートする場合、クラスター内のすべての稼働中ノードは同じメジャーおよびマイナーバージョンを使用している必要があります。パッチバージョンは異なっても構いません。ノードのバージョンがこの要件を満たさないか、ノードのバージョンが取得できない場合、EMQXはインポート開始前にリクエストを拒否し、HTTP `400`レスポンスと`BAD_REQUEST`エラーコードを返します。エラーメッセージには各ノードとその`major.minor`バージョンがリストされます。バージョンが不明な場合は`unknown`と表示されます。再試行前に、すべての稼働中ノードのバージョンが取得可能であり、かつ同じメジャーおよびマイナーバージョンであることを確認してください。
- [コアノード＋レプリカノード](../develop/cluster/mria-introduction.md)モードが有効な場合、データインポートはコアノードでのみ実行可能です。実際のインポート動作には影響せず、データはコアノードとレプリカノードを含むすべてのクラスター内ノードにレプリケートされます。コアノードで操作することで正しいデータインポートが保証されます。
- データファイルの名前は変更できません。

上記の条件を満たさない場合、インポート処理は中止され、対応するエラーメッセージが表示されます。

データインポート中、対象のEMQXクラスターに存在しないデータは挿入され、競合がある場合は更新されます。インポート処理は既存のデータを削除しません。

#### Namespaceスコープのインポート動作

EMQX 6.3.0以降、特定のNamespaceにバックアップをインポートする場合、EMQXはそのNamespaceでサポートされている設定ルートのみを適用します。バックアップ内のNamespace設定にクラスター全体に関わる認証、認可、ExHook、リスナーなどのルートが含まれている場合、EMQXはそれらのルートをスキップし、グローバル設定には書き込みません。グローバルインポートはクラスター全体の設定を適用し続けます。

EMQXはスキップされたルートをリストした`data_import_skipped_global_roots`警告をログに記録し、サポートされているルートのインポートを継続します。これらのクラスター全体のルートをスキップしてもインポート全体は失敗しません。CLI経由のインポートではコマンド出力にスキップされたルートが表示されます。ダッシュボードやREST API経由のインポートではEMQXログで警告を確認してください。

::: tip 特別な注意点

まれに既存データとインポートデータが互換性がない場合があります。例えば、EMQXクラスターが組み込みデータベース認証を使用し、ソルト位置を「サフィックス（接尾）」に設定しているのに対し、インポートデータは「プレフィックス（接頭）」に設定している場合、インポート後に新しい設定が有効となり、以前作成された古いユーザー資格情報は使用できなくなります。

そのため、データをクリアせずにEMQXクラスターにデータをインポートする際は十分に注意してください。

:::

#### セキュリティプロファイルの互換性

[セキュリティプロファイル](access-control/security-profile.md)はノードのセキュリティ関連のデフォルト動作セットを選択します。EMQXは`legacy`と`hardened`のプロファイルを提供しています。EMQX 6.3.0以降、インポート時にバックアップに記録されたセキュリティプロファイルをチェックします。バックアップファイルのアップロードはこのチェックやデータの復元を行いません。

| バックアップのセキュリティプロファイル | 対象ノードのセキュリティプロファイル | デフォルトのインポート結果 |
| --- | --- | --- |
| `hardened` | `hardened` | 許可される |
| `legacy` | `hardened` | 明示的に不一致を許可しない限り拒否される |
| EMQX 6.3.0以前に作成されたメタデータなしのバックアップ | `hardened` | `legacy`として扱われ、不一致を許可しない限り拒否される |
| 任意のプロファイル | `legacy` | 許可される |

この表はセキュリティプロファイルチェックのみを示しています。不一致を許可してもこのチェックのみがバイパスされ、その他のバックアップ互換性チェックは引き続き適用されます。

::: warning 重要なお知らせ
`legacy`で取得したデータを`hardened`ノードにリストアすると、リストア後の動作が変わる可能性があります。

- `node.default_listener_address`が設定されていない対象ノードでは、ポートのみ設定されたMQTTおよびダッシュボードHTTPリスナーは全ネットワークインターフェースではなくループバックに解決されます。
- 空または完全に無効化された認証チェーンはすべてのクライアントを拒否します（許可しません）。
- リストアされたダッシュボードアカウントがデフォルトパスワードを使用している場合、ログインできません。
- `legacy`が無視していた認証および認可バックエンドの障害は操作拒否の原因となります。

セキュリティプロファイルの違いについては[こちら](access-control/security-profile.md)を確認し、不一致を許可する前にリスクを理解してください。
:::

## ダッシュボードでのバックアップファイル管理

グローバル管理者は**Global**または特定の[Namespace](./multi-tenancy/namespace-overview.md)でバックアップファイルを管理できます。Namespace管理者は割り当てられたNamespace内のバックアップファイルを管理およびダウンロードできますが、**Global**や他のNamespaceのバックアップファイルにはアクセスできません。

:::tip

- ダッシュボードによるバックアップとリカバリはEMQX Enterpriseエディションv5.4.0以降で利用可能です。
- CLIでエクスポートしたバックアップファイルもダッシュボードのバックアップとリカバリページで管理可能です。

:::

1. ダッシュボードにログインし、**System** -> **Backup & Restore**に移動します。

2. グローバル管理者の場合、Namespaceセレクターから**Global**または特定のNamespaceを選択します。ページは選択したスコープのバックアップファイル一覧を読み込みます。Namespaceを選択した場合、一覧上部の通知で対象Namespaceを確認してください。

   Namespace管理者はセレクターが表示されません。EMQXはバックアップ操作を割り当てられたNamespaceに制限します。

3. データをエクスポートするには、**Create**をクリックします。グローバル管理者は**Global**ビューでのみバックアップを作成可能です。特定のNamespaceを選択すると**Create**は無効になります。Namespace管理者は割り当てられたNamespaceのバックアップを作成できます。

   バックアップファイル一覧には以下の情報が表示されます。

   - **File Name**：バックアップファイル名
   - **Node Name**：バックアップファイルが保存されているノード名。バックアップがそのノードのデータのみを含むことを意味しません。
   - **Created At**：バックアップ作成日時
   - **File Size**：バックアップファイルサイズ

4. バックアップファイルを選択したスコープに追加するには、**Upload**をクリックします。ファイルのアップロードはデータのリストアを行いません。特定のNamespaceの場合、成功メッセージに対象Namespaceが表示されます。アップロード成功後、ファイルがバックアップファイル一覧に表示されていることを確認してください。

5. バックアップファイルを管理するには、**Actions**列の以下のボタンをクリックします。

   - **Download**：バックアップファイルをローカルデバイスにダウンロードします。EMQX 6.3.3以降、管理者のみが管理対象スコープ内のバックアップファイルをダウンロード可能です。ビューアはバックアップファイル一覧の閲覧は可能です。
   - **Delete**：選択したスコープからバックアップファイルを削除します。
   - **Restore**：選択したスコープにバックアップファイルをインポートします。特定のNamespaceを選択している場合、リストア確認ダイアログで対象Namespaceを確認してください。**Allow Security Profile Mismatch**のチェックボックスはデフォルトでオフです。[セキュリティプロファイルの互換性](#セキュリティプロファイルの互換性)のリスクを理解し受け入れた場合のみ選択してください。リストア成功後、成功メッセージに対象Namespaceが表示されていることを確認してください。

特定Namespaceビューではアップロード、ダウンロード、削除、リストア操作はそのNamespaceに適用されます。グローバル管理者はこのビューでバックアップファイルの管理およびリストアが可能ですが、バックアップの作成はできません。

### REST APIによるバックアップファイル管理

グローバル管理者は以下のエンドポイントにオプションの`namespace`クエリパラメータを渡せます。

- `GET /api/v5/data/files`：バックアップファイル一覧取得
- `POST /api/v5/data/files`：バックアップファイルアップロード
- `GET /api/v5/data/files/{filename}`：バックアップファイルダウンロード
- `DELETE /api/v5/data/files/{filename}`：バックアップファイル削除
- `POST /api/v5/data/import`：バックアップファイルインポート

グローバル管理者が`namespace`を省略した場合、操作は**Global**のバックアップファイルに適用されます。Namespace管理者が呼び出した場合、EMQXはパラメータを無視し、割り当てられたNamespaceに操作を適用します。

`POST /api/v5/data/import`のリクエストボディのオプションフィールド`allow_security_profile_mismatch`はデフォルトで`false`です。`legacy`プロファイルでエクスポートされたバックアップやセキュリティプロファイルメタデータがないバックアップを`hardened`ノードに互換性リスクを承諾した上でインポートする場合にのみ`true`に設定してください。例：

```json
{
  "filename": "emqx-export-2026-09-01-08-30-00.000.tar.gz",
  "allow_security_profile_mismatch": true
}
```

## CLI例

以下はコマンドラインインターフェースを使ったデータのインポートおよびエクスポート例です。

1. データをエクスポートします。エクスポートファイルの名前形式は`emqx-export-YYYY-MM-DD-HH-mm-ss.sss.tar.gz`で、エクスポート先は`<EMQX data directory>/backup`です。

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
2. データをインポートします。インポートするファイル名は絶対パスまたは相対パスで指定可能です。ファイルが`<EMQX data directory>/backup`ディレクトリにある場合は、パスなしのベース名でも指定できます。例：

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

    # EMQXルートディレクトリからの相対パスでファイルをインポート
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

    # `<EMQX data directory>/backup`ディレクトリからファイルをインポート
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

   `legacy`プロファイルでエクスポートされたバックアップやセキュリティプロファイルメタデータがないバックアップを、互換性リスクを確認した上で`hardened`ノードにインポートする場合は、`--allow-security-profile-mismatch`を付けて実行してください。

   ```bash
   ./emqx ctl data import emqx-export-2026-09-01-08-30-00.000.tar.gz --allow-security-profile-mismatch
   ```
