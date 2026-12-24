# 設定ファイル

ユーザーは設定ファイルまたは環境変数を使ってEMQXを設定できます。本節では主にEMQXの設定ファイルを紹介し、EMQXで最もよく使われる機能の基本的な設定方法を説明します。詳細な設定項目と解説については、[EMQX Enterprise Configuration Manual](https://docs.emqx.com/en/enterprise/v@EE_VERSION@/hocon/)をご参照ください。

## 設定ディレクトリ

EMQXをインストールすると、設定および実行時データを管理するための一連のディレクトリが作成されます。これらのディレクトリは主に以下の2つのカテゴリに分かれます。

- **静的設定ディレクトリ（`etc`）**：読み取り専用で、不変または静的な設定ファイルを含みます。
- **動的設定ディレクトリ（`data/configs`）**：書き込み可能で、実行時に生成または動的に更新される設定ファイルを格納します。

### 静的設定ディレクトリ（`etc`）

`etc`ディレクトリには、EMQXの初期設定を定義する設定ファイルが格納されます。これらのファイルは通常、デプロイ時やアップグレード時に変更され、実行時は安定性を確保するために読み取り専用となっています。`etc`ディレクトリの場所はインストール方法によって異なります。

| インストール方法                              | パス              |
| -------------------------------------------- | ----------------- |
| RPMまたはDEBパッケージでインストール         | `/etc/emqx`       |
| Dockerコンテナで実行                         | `/opt/emqx/etc`   |
| ポータブル圧縮パッケージから展開             | `./etc`           |

EMQX 6.3.0以降、RPMおよびDEBインストールでは`/opt/emqx/etc`が`/etc/emqx`へのシンボリックリンクとして含まれています。

### 動的設定ディレクトリ（`data/configs`）

実行時、EMQXはダッシュボード、REST API、CLIを通じて動的な再設定を許可しています。これらのツールで行われた変更は`data/configs`ディレクトリに保存され、セッションをまたいで永続化されます。このディレクトリの場所もインストール方法によって異なります。

| インストール方法                              | パス                      |
| -------------------------------------------- | ------------------------- |
| RPMまたはDEBパッケージでインストール         | `/var/lib/emqx/configs`   |
| Dockerコンテナで実行                         | `/opt/emqx/data/configs`  |
| ポータブル圧縮パッケージから展開             | `./data/configs`          |

EMQX 6.3.0以降、RPMおよびDEBインストールでは`/opt/emqx/data`が`/var/lib/emqx`へのシンボリックリンクとして含まれており、したがって`/opt/emqx/data/configs`は`/var/lib/emqx/configs`に解決されます。カスタムデータディレクトリを設定してもこのシンボリックリンクは更新されません。

::: tip
`node.data_dir`設定や環境変数`EMQX_NODE__DATA_DIR`を変更することでデータディレクトリを変更可能です。ただし、クラスターを構成している場合は、すべてのノードで同一のディレクトリパスを使用する必要があります。
:::

設定ファイルの内容が重複することは推奨されませんが、もし重複があった場合は事前定義された上書きルールに従って競合が解決されます。詳細は[Config Override Rules](#config-override-rules)をご参照ください。

## 設定例

[Schema](#schema)セクションには詳細なリファレンスがありますが、設定例はEMQXの設定を理解し適用するのに役立ちます。

- RPMまたはDEBパッケージでEMQXをインストールした場合は、`etc/emqx/examples`ディレクトリに設定例があります。
- DockerコンテナでEMQXを実行している場合は、`opt/emqx/etc/examples`ディレクトリに設定例があります。

## ベース設定ファイル

EMQX 5.8.4以降、`etc`ディレクトリに`base.hocon`というベース設定ファイルが存在します。このファイルにはデフォルト設定が含まれ、実行時により上位の設定ファイルで上書き可能です。

例えば、認証の基本設定でデプロイを開始し、その後ダッシュボードUIからより複雑な設定で上書きすることができます。

`node`や`cluster`のような不変設定については、デプロイ固有の値であり実行時に変更すべきでない場合、環境変数を使うことも可能です。詳細は[Environment Variables](#environment-variables)および[Config Override Rules](#config-override-rules)をご覧ください。

::: tip
`base.hocon`ファイルはクラスター間で同期されず、そのファイルが存在するノードにのみ適用されます。
:::

## 設定書き換えファイル

`data/configs`ディレクトリ内の`cluster.hocon`ファイルにはクラスター全体の設定項目が含まれています。ダッシュボード、REST API、CLIからの設定変更はこのファイルに永続化されます。

クラスター内のノードが再起動されたり新しいノードが追加された場合、そのノードは自動的にクラスター内の他ノードから`cluster.hocon`ファイルをコピーして適用します。このため、手動での編集は推奨されません。

このファイルの設定は`base.hocon`の設定に上書きして適用されます。設定の上書き階層については[Config Override Rules](#config-override-rules)をご参照ください。

EMQX 5.1以降、クラスター設定の変更があると`cluster.hocon`ファイルのバックアップが上書き前に作成されます。バックアップファイルはノードのローカル時間でタイムスタンプが付けられ、最大10個まで保持されます。

## 不変設定ファイル

後方互換性のため、`emqx.conf`ファイルは`node`や`cluster`の重要なシステム設定に対して引き続き利用可能です。このファイルは`base.hocon`や`cluster.hocon`より優先度が高いですが、環境変数よりは低い優先度です。意図的にこの優先度を利用し、パッケージのアップグレードでこのファイルのデフォルトが更新されることを理解している場合を除き、変更は避けてください。

設定の上書きについては[Config Override Rules](#config-override-rules)を参照してください。

## 設定パス

EMQXでは設定値をドット区切りのパスで参照できます。これはツリー構造に似ており、ルート（常にStruct）から始まり、各セグメントはフィールド名またはMapのキーを指します。配列要素の場合は1始まりのインデックスを使います。

設定パスの例：

```bash
node.name = "emqx.127.0.0.1"
zone.zone1.max_packet_size = "10M"
authentication.1.enable = true
```

## HOCON設定フォーマット

EMQX v5.0以降、設定ファイルフォーマットとして[Human-Optimized Config Object Notation (HOCON)](https://github.com/emqx/hocon)を採用しています。

HOCONは人間が読みやすいデータフォーマットであり、JSONのスーパーセットです。継承や結合、クォートなどの機能により設定作業をより簡素化します。

**HOCON構文例：**

JSONに似たオブジェクトで表現可能です。

```bash
node {
  name = "emqx@127.0.0.1"
  cookie = "mysecret"
  cluster_call {
    retry_interval  =  1m
  }
}
```

またはフラットな形式でも記述できます。

```bash
node.name = "127.0.0.1"
node.cookie = "mysecret"
node.cluster_call.retry_interval = "1m"
```

このフラット形式は過去のEMQXバージョンとの互換性を保ちつつ、使い方が異なります。

HOCONでは文字列の両端にクォートを付けることを推奨します。特殊文字を含まない文字列はクォートなしでも構いません（例：`foo`、`foo_bar`）。一方、フラット形式では`=`の右側のすべてを値として扱います。

HOCON構文の詳細は[HOCON Documentation](https://github.com/lightbend/config/blob/main/HOCON.md)をご覧ください。

## 環境変数

設定ファイルに加えて、環境変数でEMQXを設定することも可能です。

例えば、環境変数`EMQX_NODE__NAME=emqx2@127.0.0.1`は以下の設定を上書きします。

```bash
# emqx.conf
node {
  name = "emqx@127.0.0.1"
}
```

設定項目と環境変数の変換ルールは以下の通りです。

1. 設定ファイルの`.`区切りは環境変数で使えないため、EMQXは`__`（ダブルアンダースコア）を区切り文字として使用します。
2. 他の環境変数と区別するため、すべての環境変数名の先頭に`EMQX_`を付加します。
3. 環境変数の値はHOCON値として解析されるため、複雑なデータ型も渡せます。値に`:`、`=`、`#`などのHOCON特殊文字を含む場合は、ダブルクォート`"`で囲みリテラル文字列として扱わせる必要があります。特に`#`はHOCONの行コメント開始文字なので、クォートなしだと`#`以降がコメントとして無視されます。

変換例：

```bash
# 環境変数

## localhost:1883は構造体{"localhost": 1883}として解析されるため、ダブルクォートで囲む必要がある
export EMQX_LISTENERS__SSL__DEFAULT__BIND='"127.0.0.1:8883"'

## HOCON配列を文字列として直接渡す
export EMQX_LISTENERS__SSL__DEFAULT__SSL_OPTIONS__CIPHERS='["TLS_AES_256_GCM_SHA384"]'


# 設定ファイル
listeners.ssl.default {
    ...
    bind = "127.0.0.1:8883"
    ssl_options {
      ciphers = ["TLS_AES_256_GCM_SHA384"]
    }
  }
}
```

::: warning `#`、`:`、`=`を含む値について

パスワードなどに`#`を含む場合、`#`はHOCONの行コメント開始文字なので以下のようにするとパスワードが途中で切れてしまいます。

```bash
export EMQX_DASHBOARD__DEFAULT_PASSWORD="MQtt#123"
```

この場合、パスワードは`MQtt`と解釈され、`#123`はコメントとして無視されます。リテラルとして渡すには**HOCONレベルの**ダブルクォートで囲み、パーサーに`"MQtt#123"`として認識させる必要があります。

```bash
# 正しい例 — HOCONパーサーが受け取る値は "MQtt#123"
export EMQX_DASHBOARD__DEFAULT_PASSWORD='"MQtt#123"'

# 同様の効果、シェル用に内側のクォートをエスケープ
export EMQX_DASHBOARD__DEFAULT_PASSWORD="\"MQtt#123\""
```

`:`や`=`を含む値も同様です。URLエンコード（例：`%23`）は無効で、EMQXは環境変数値をURLデコードしません。

:::

::: tip なぜ一部のクォートなし値は通り、一部は通らないのか

EMQXは環境変数の値を`fake_key=<値>`としてHOCON解析を試みます。解析に成功すればその値を使い、失敗すれば生文字列を使います。例えば`EMQX_..._PASSWORD="abc#def"`は有効なHOCONで`#def`がコメント扱いされるため`abc`になりますが、`EMQX_..._PASSWORD=".abc#def"`は無効なHOCONなので生文字列のまま`.abc#def`となります。HOCONクォートで囲むことで動作が明確になります。

:::

::: tip

EMQXは未定義のルートパス（例：`EMQX_UNKNOWN_ROOT__FOOBAR`）は無視します。  

既知のルートパスに未知のフィールド名が設定されると、起動時に`warning`ログを出力します。例えば`enable`を誤って`enabled`にした場合、以下のように出力されます。

```bash
[warning] unknown_env_vars: ["EMQX_AUTHENTICATION__ENABLED"]
```

:::

::: tip
EMQX 6.3.0以降、`EMQX_FEATURES`は[feature gates](../../get-started/deploy/feature-gates.md)用の特別な起動環境変数です。HOCON設定パスにはマッピングされず、`cluster.hocon`にも保存されず、EMQX起動時のみ解決されます。
:::

### 起動時環境変数

ほとんどの`EMQX_`プレフィックス付き環境変数は`emqx.conf`の設定を上書きしますが、設定ファイル解析前にEMQX自体の動作を制御する変数もあります。これらは`emqx.conf`に対応する設定がありません。

- `EMQX_FEATURES`：ノードが起動するアプリケーションセットを選択（例：`FULL`や`ESSENTIAL`）。
- `EMQX_SECURITY_PROFILE`：ノード全体のセキュリティプロファイルを選択（`legacy`または`hardened`）。

EMQX 6.3.0以降、`emqx`コマンドは実行時に`etc/emqx.env`から環境変数を読み込みます。サービス起動、フォアグラウンド起動、`emqx ctl`実行時も含みます。RPM/DEBインストールでは`/etc/emqx/emqx.env`にあります。systemdユニットを編集する代わりにこのファイルで起動時環境変数を設定してください。

- ファイル内の設定は環境から継承した変数を上書きします。
- パッケージアップグレード時も編集内容は保持されます。
- ファイルには起動時変数がコメント行で記載されており、例えば`#KEY="${KEY:-default}"`のようになっています。コメント解除して式を変更しなければ、環境変数が空でなければその値を使い、空ならデフォルトを使います。値を上書きしたい場合は`KEY=value`のように式を置き換えてください。
- 起動時環境変数を変更したらEMQXノードを再起動してください。
- 通常の`EMQX_`プレフィックス付き上書き変数（例：`EMQX_NODE__COOKIE`）もこのファイルで設定可能です。

## 設定上書きルール

EMQXでは設定値は階層的に適用され、以下の上書きルールがあります。

- 同一ファイル内では後に定義された値が前の値を上書きします。
- 上位の設定が下位の設定を置き換えます。

設定の優先順位は以下の通りです。

`base.hocon < cluster.hocon < emqx.conf < 環境変数`

つまり、`base.hocon`の設定は最も優先度が低く、より優先度の高いファイルで上書き可能です。`EMQX_`で始まる環境変数が最も優先されます。

::: tip
バージョン5.8.4以前は`base.hocon`ファイルが存在しませんでした。優先順位は同じですが`base.hocon`はありません。
:::

ダッシュボードUI、HTTP API、CLIからの変更は実行時に`cluster.hocon`に永続化され即時反映されます。ただし、同じ設定項目が`emqx.conf`や環境変数で異なる値に設定されている場合、ノード再起動後に変更が元に戻ることがあります。

混乱を避けるため、**`emqx.conf`と`cluster.hocon`間で設定を重複させないでください**。

::: tip
1. 古いEMQXバージョン（例：5.0.2/v5.0.22以前）では`cluster-override.conf`ファイルが存在し、設定優先順位は`emqx.conf < ENV < HTTP API (cluster-override.conf)`でした。
2. これらの古いバージョンから最新にアップグレードしても優先順位は変わらず、互換性維持のため`cluster.hocon`は作成されません。
3. `cluster-override.conf`機構は5.1で廃止されました。
:::

### 上書き例

以下の設定では、最後の行で`level`の`debug`値が先の`error`を上書きしますが、`enable`フィールドは変更されません。

```bash
log {
  console {
    enable = true
    level = error
  }
}

## コンソールログのレベルをdebugに設定し、他の設定は維持
log.console.level = debug
```

パケットサイズ制限は最初に1MBに設定され、その後10MBに上書きされます。

```bash
zones {
  zone1 {
    mqtt.max_packet_size = 1M
  }
}
zones.zone1.mqtt.max_packet_size = 10M
```

### 配列要素の上書き

EMQXの配列は以下の2つの表現方法があります。

- リスト形式（例：`[1, 2, 3]`）
- マップ形式（サブスクライブ用、例：`{"1"=1, "2"=2, "3"=3}`）

以下の3つは同等です。

```bash
authentication.1 = {...}
authentication = {"1": {...}}
authentication = [{...}]
```

この特徴を利用して配列の要素を簡単に上書きできます。例えば：

```bash
authentication  = [
  {
    enable = true,
    backend = "built_in_database",
    mechanism = "password_based"
  }
]

# 最初の要素の`enable`フィールドを上書き
authentication.1.enable = false
```

::: tip

リスト形式の配列は完全に上書きされ、元の値は保持できません。例えば：

```bash
authentication = [
  {
    enable = true
    backend = "built_in_database"
    mechanism="password_based"
  }
]

## 以下の方法では最初の要素の`enable`以外のフィールドが失われる
authentication = [{ enable = true }]
```

:::

### ゾーンの上書き

EMQXのゾーンは設定をグループ化する概念です。リスナーの`zone`フィールドにゾーン名を設定すると、そのゾーンに紐づいたリスナーに接続したMQTTクライアントはゾーンの設定を継承し、グローバル設定を上書きできます。

::: tip
デフォルトではリスナーは`default`という名前のゾーンに紐づいています。`default`ゾーンは論理的なグループであり、設定ファイルには存在しません。
:::

ゾーンレベルで上書き可能な設定項目は以下の通りです。

- `mqtt`：MQTT接続やセッション設定。特定ゾーンでMQTTメッセージの最大パケットサイズを大きくするなど。
- `force_shutdown`：強制シャットダウンのポリシー。
- `force_gc`：Erlangプロセスのガベージコレクションの微調整。
- `flapping_detect`：クライアントのフラッピング検知。
- `durable_sessions`：セッション永続化設定。特定ゾーンでMQTTセッションの永続化を有効化など。

EMQX 5系のデフォルト設定ファイルにはゾーンは含まれていません。これは4系の`internal`と`external`という2つのデフォルトゾーンとは異なります。

ゾーンを作成するには設定ファイルで定義します。例：

```bash
zones {
  # 複数のゾーンを定義可能
  my_zone1 {
    # ゾーンはグローバル設定と同じスキーマを共有
    mqtt {
      # このゾーンの接続でより大きなパケットサイズを許可
      max_packet_size = 10M
    }
    force_shutdown {
      # このゾーン固有の設定
      ...
    }
    durable_sessions {
      # このゾーンでセッション永続化を有効化
      enable = true
      ...
    }
  }
  my_zone2 {
    ...
  }
}
```

リスナーで`zone`フィールドに作成済みのゾーン名を設定します。

```bash
listeners.tcp.default {
    bind = 1883
    zone = my_zone1
    ...
}
```

## 設定コード管理のベストプラクティス

EMQXの設定をソース管理や自動化システムで管理する場合、以下のルールを推奨します。

- 設定コードは`base.hocon`に置く。
- `cluster.hocon`を手動編集したり、自分の`cluster.hocon`をマウントしない。
- `emqx.conf`は優先度が高いこととアップグレード時の影響を理解した上でのみ変更する。
- ダッシュボード、API、CLIで変更しない単純な上書きは環境変数で行う。

設定コードの真実のソースは`base.hocon`です。ノード起動時に静的設定ディレクトリから読み込まれ、パッケージングやイメージビルド、構成管理、GitOpsワークフローで管理可能です。ダッシュボード、REST API、CLIでの実行時変更は`cluster.hocon`に永続化され、`base.hocon`の上に重ねられます。

例として、リスナー、ログ、認証、認可、データ統合のベースラインを`base.hocon`に保持できます。

```bash
# base.hocon
listeners.tcp.default {
  bind = "0.0.0.0:1883"
  max_connections = 1024000
}

log.console {
  enable = true
  level = warning
}

authentication = [
  {
    mechanism = password_based
    backend = built_in_database
    user_id_type = username
  }
]
```

`cluster.hocon`を設定コードの真実のソースとして使わないでください。実行時にEMQXがこのファイルを管理し、ダッシュボード、REST API、CLIが書き換え、上書き前にバックアップを作成し、クラスター内ノード間でコピーされます。手動編集やマウントは実行時の更新と競合したり上書きされる可能性があります。

`emqx.conf`は配布パッケージにベースライン設定ファイルとして同梱されています。変更しなければアップグレード時に新バージョンの保守的なデフォルト変更を取り込みやすくなります。`emqx.conf`で設定した項目は`base.hocon`や`cluster.hocon`より優先度が高いため、同じ項目の実行時変更は動作しているように見えてもノード再起動後に元に戻ることがあります。意図的にこの挙動を利用する場合のみ`emqx.conf`を使ってください。

環境変数は最も優先度が高く、単純でデプロイ固有の値、特に実行時に変更すべきでない値に適しています。

```bash
export EMQX_NODE__NAME='emqx@node1.example.net'
export EMQX_NODE__COOKIE='mysecret'
export EMQX_CLUSTER__DISCOVERY_STRATEGY='static'
export EMQX_CLUSTER__STATIC__SEEDS='["emqx@node1.example.net", "emqx@node2.example.net"]'
```

環境変数はすべての設定ファイルを上書きするため、オペレーターが後からダッシュボード、API、CLIで調整することが想定される設定には使わないでください。

## スキーマ

HOCONオブジェクトの型安全性を高めるため、EMQXはスキーマを導入しています。このスキーマはデータ型、フィールド名、メタデータを定義し、設定値の検証などに利用されます。

[EMQX Enterprise Configuration Manual](https://docs.emqx.com/en/enterprise/v@EE_VERSION@/hocon/)はこのスキーマから生成されています。

::: tip
ゾーンの設定スキーマは各グループで共通のため、設定マニュアルには含まれていません。例えば`zones.my_zone1.mqtt {...}`は`mqtt {...}`と同じスキーマです。
:::

### プリミティブデータ型

設定マニュアルのプリミティブ型はほぼ自明で、詳細な説明は不要です。以下に主な型を示します。

#### Integer

整数。例：`42`、`-3`、`0`。

#### Integer(Min..Max)

指定範囲内の整数。例：`1..+inf`は1以上の正の整数を意味します。

#### Enum(symbol1, symbol2, ...)

列挙型。事前定義されたシンボルのいずれかのみ許容。例：`Enum(debug,info,warning,error)`はログレベル。

#### String

文字列型。複数の形式をサポートします。

- **クォートなし**：特殊文字を含まない単純な識別子や名前に適します（詳細は下記）。
- **クォート付き文字列**：特殊文字や空白を含む場合はダブルクォート`"`で囲み、必要に応じてバックスラッシュ`\`でエスケープします。例：`"line1\nline2"`。
- **三重クォート文字列**：`"""`で囲み、エスケープ不要（`\`は例外）で複雑な内容を含められます。三重クォートに隣接するクォートはエスケープが必要です。
- **インデント付き三重クォート文字列**：`"""~`と`~"""`で囲み、EMQX 5.6以降で導入。設定ファイル内でインデントを保持でき、複数行や整形テキストに適します。

**クォートなし文字列の注意点：**

- 禁止文字：`$`、`"`、`{`、`}`、`[`、`]`、`:`、`=`、`,`、`+`、`#`、`` ` ``、`^`、`?`、`!`、`*`、`&`、`\`、空白。
- `//`で始めない（コメント開始と誤認されるため）。
- `true`、`false`、`null`で始めない（ブールやnullと誤認されるため）。

**三重クォート文字列のガイドライン：**

- 三重クォートに隣接するクォートはエスケープするか`~`区切りを使う。
- 複数行文字列はスペース（タブ不可）によるインデントをサポート。インデントレベルは最小の先頭スペース数で決定。

例：

```
rule_xlu4 {
  sql = """~
    SELECT
      *
    FROM
      "t/#"
  ~"""
}
```

HOCONの文字列クォート規則の詳細は[HOCON仕様](https://github.com/lightbend/config/blob/main/HOCON.md#unquoted-strings)を参照してください。

EMQX独自のインデント付き三重クォートの詳細は[emqx/hocon.git README](https://github.com/emqx/hocon?tab=readme-ov-file#divergence-from-spec-and-caveats)を参照してください。

#### String("constant")

定数文字列。単一値の列挙型（Enum）として機能し、特定の設定やモードの静的値を定義するのに使います。

#### Boolean

`true`または`false`（大文字小文字区別あり）。

#### Float

浮動小数点数。例：`3.14`、`-0.001`。

#### Duration

人間に読みやすい時間の長さを表します。フォーマットの例と説明があります。

#### Duration(s)

秒単位の精度を持つDuration型。詳細と例があります。

#### Secret

パスワードやトークンなど機密情報用の型。使用方法と重要性の説明があります。

### 複合データ型

EMQXのHOCON設定における複合型は、他の複合型やプリミティブ値を含めることができるデータ構造を表します。階層的で柔軟なデータ表現を可能にします。

#### Struct `Struct(name)`

フィールドを中括弧`{}`で囲んだ構造体。`name`はフィールド名と型を指定するスキーマの参照です。

#### Map `Map($name->Type)`

Structに似ていますが、フィールド名が事前定義されていません。

`$name`は任意の文字列（`.`を含まない）で、エンティティや属性の名前を表します。`Type`はすべての値が同じ型であることを示し、均一なデータコレクションを可能にします。

#### OneOf `OneOf(Type1, Type2, ...)`

複数の型のいずれかを取るユニオン型。あるフィールドが複数の型のいずれかを許容する場合に使います。例：`String(infinity)`または`Duration`のどちらか。

#### Array `Array(Type)`

指定した`Type`の要素からなる配列。

::: tip

Mapのフィールド名が正の整数の場合、`Array`の代替表現として解釈されます。例：

```bash
myarray.1 = 74
myarray.2 = 75
```

は`myarray = [74, 75]`と解釈され、配列要素の上書きに便利です。

:::

### Variform式

Variformは文字列操作と実行時評価のための軽量で表現力豊かな言語です。完全なプログラミング言語ではなく、EMQXの設定内に埋め込んで動的に文字列操作を行うための専門ツールです。

::: tip
Variform式は特定の設定項目にのみ適用されます。明示されていない限り使用しないでください。
:::

::: tip NULL値について
Variform式では値のバインディング参照や部分式の評価が未定義値となる場合があり、これは空文字列（`''`）で表されます。

JSONで`null`のフィールドは未定義値（空文字列）として扱われ、文字列`"null"`とは異なります。
:::

#### 構文

例：

```js
function_call(clientid, another_function_call(username))
```

この式は`clientid`と`username`を組み合わせて新しい文字列値を生成します。

Variformは以下のリテラルをサポートします。

- ブール値：`true`または`false`
- 整数：例`42`
- 浮動小数点数：例`3.14`
- 文字列：シングルクォート`'`またはダブルクォート`"`で囲むASCII文字
- 配列：`[`と`]`で囲み、`,`で区切る
- 変数：事前定義された値の参照（例：`clientid`）
- 関数：組み込み関数（例：`concat([...])`）

Variformは以下をサポートしません。

- 算術演算
- ループ
- ユーザー定義変数
- ユーザー定義関数
- 例外処理やエラー回復
- 文字列リテラル内のエスケープシーケンス（特殊文字のアンエスケープは`unescape`関数を呼び出す）

以下はVariform式を埋め込んだ設定例です。

```js
mqtt {
    client_attrs_init = [
        {
            # client IDの最初の`-`までのプレフィックスを抽出
            expression = "nth(1, tokens(clientid, '-'))"
            # client_attrs.groupとして設定
            set_as_attr = group
        }
    ]
}
```

::: tip
アンエスケープ関数が必要な場合、HOCON設定で三重クォート文字列`"""`を使うと二重エスケープ不要で便利です。

例：

```
#### 複数行のclient IDで最初の行を取得
expression = """nth(1, tokens(clientid, unescape('\n')))"""
```
:::

#### 組み込み関数

EMQXはルールエンジンの文字列関数に似た豊富な文字列、配列、乱数、ハッシュ関数を備えています。抽出したデータの操作やフォーマットに利用可能です。例えば`lower()`、`upper()`、`concat()`は文字列の整形に、`hash()`や`hash_to_range()`はハッシュや範囲マッピングに使います。

利用可能な関数の例：

- **文字列関数**：
  - [文字列操作関数](../../develop/data-integration/rule-sql-builtin-functions.md#string-operation-functions)
  - 新関数`any_to_string/1`：任意の中間値を文字列に変換
- **配列関数**：`nth/2`など（[参照](../../develop/data-integration/rule-sql-builtin-functions.md#nth-n-integer-array-array-any)）
- **トピック関数**：
  - `topic_join(Words)`：配列のトピックレベルを`/`で結合しMQTTトピックやフィルターを生成。例：`topic_join(['devices', clientid, '#'])`は`devices/<clientid>/#`を生成。
  - `topic_join(Parent, Word)`：`Parent`トピックに`Word`を追加。`Parent`が`/`で終わる場合は区切り文字を追加しない。
  - `topic_match(Topic, Filter)`：MQTTトピックがフィルターにマッチするか判定し、`true`または`false`を返す。例：`topic_match(topic, topic_join(['devices', clientid, '#']))`はクライアント固有のトピックフィルターにマッチするか確認。
  - `topic_split(Topic)`：MQTTトピックを`/`で分割しトピックレベルの配列を返す。
- **乱数関数**：`rand_str`、`rand_int`
- **スキーマレスエンコード/デコード関数**：
  - [bin2hexstr(Data)](../../develop/data-integration/rule-sql-builtin-functions.md#bin2hexstr-data-binary-string)
  - [hexstr2bin(Data)](../../develop/data-integration/rule-sql-builtin-functions.md#hexstr2bin-data-string-binary)
  - [base64_decode(Data)](../../develop/data-integration/rule-sql-builtin-functions.md#base64-decode-data-string-bytes-string)
  - [base64_decode(Data, 'no_padding')](../../develop/data-integration/rule-sql-builtin-functions.md#base64-decode-data-string-bytes-string) (6.0.2以降)
  - [base64_decode(Data, 'no_padding', 'urlsafe')](../../develop/data-integration/rule-sql-builtin-functions.md#base64-decode-data-string-bytes-string) (6.0.2以降)
  - [base64_encode(Data)](../../develop/data-integration/rule-sql-builtin-functions.md#base64_encodedata-binary-string---string)
  - [base64_encode(Data, 'no_padding')](../../develop/data-integration/rule-sql-builtin-functions.md#base64_encodedata-binary-string-option1-string---string) (6.0.2以降)
  - [base64_encode(Data, 'no_padding', 'urlsafe')](../../develop/data-integration/rule-sql-builtin-functions.md#base64_encodedata-binary-string-option1-string---string) (6.0.2以降)
  - `int2hexstr(Integer)`：整数を16進文字列に変換（例：15 → 'F'）
- **ハッシュ関数**：
  - `hash(Algorithm, Data)`：`Algorithm`は`md4`、`md5`、`sha`（`sha1`）、`sha224`、`sha256`、`sha384`、`sha512`、`sha3_224`、`sha3_256`、`sha3_384`、`sha3_512`、`shake128`、`shake256`、`blake2b`、`blake2s`のいずれか
  - `hash_to_range(Input, Min, Max)`：`sha256`で`Input`をハッシュ化し、`Min`から`Max`までの整数にマッピング（`Min <= X <= Max`）
  - `map_to_range(Input, Min, Max)`：`Input`を`Min`から`Max`までの整数にマッピング（`Min <= X <= Max`）
- **比較関数**：
  - `num_eq(A, B)`：数値が等しい場合`true`、そうでなければ`false`
  - `num_neq(A, B)`：数値が等しくない場合`true`、そうでなければ`false`
  - `num_gt(A, B)`：`A > B`なら`true`、そうでなければ`false`
  - `num_gte(A, B)`：`A >= B`なら`true`、そうでなければ`false`
  - `num_lt(A, B)`：`A < B`なら`true`、そうでなければ`false`
  - `num_lte(A, B)`：`A <= B`なら`true`、そうでなければ`false`
  - `str_eq(A, B)`：文字列が等しい場合`true`、そうでなければ`false`
  - `str_neq(A, B)`：文字列が等しくない場合`true`、そうでなければ`false`
  - `str_gt(A, B)`：辞書順で`A > B`なら`true`、そうでなければ`false`
  - `str_gte(A, B)`：辞書順で`A >= B`なら`true`、そうでなければ`false`
  - `str_lt(A, B)`：辞書順で`A < B`なら`true`、そうでなければ`false`
  - `str_lte(A, B)`：辞書順で`A <= B`なら`true`、そうでなければ`false`
  - `is_empty_var(V)`：変数が空か判定。Variformの空は未定義値（`undefined`）、JSONの`null`（文字列`"null"`は除く）、空文字列`""`を含む
  - `not(Bool)`：`Bool`が`false`なら`true`、`true`なら`false`。文字列も受け付け、入力が文字列なら出力も文字列

- **システム関数**：
  - `getenv(Name)`：環境変数`Name`の値を返す。ただしOS環境変数を読む際は`EMQXVAR_`プレフィックスを付加。例：`getenv('FOO_BAR')`は`EMQXVAR_FOO_BAR`を読み込む。読み込んだ値は不変。

- **データ抽出関数**：
  - `json_value(Data, Path)`：JSON文字列からドット区切りパスで値を抽出。例：`username`がJSONオブジェクトなら`json_value(username, 'shop.floor')`でフィールドにアクセス。
  - `jwt_value(Data, Path)`：JWTトークンのペイロードからドット区切りパスでクレーム値を抽出。例：`password`がカスタムクレームを含むJWTなら`jwt_value(password, 'client_attrs.unitid')`でネスト値にアクセス。
  - `is_jwt(Data)`（6.2.3以降）：`Data`がJWSコンパクト形式のJWT構造か判定。3つのドット区切りBase64URLデコード可能なセグメントがあり、ヘッダーJSONに`alg`フィールドがある場合のみ`true`。署名検証やペイロード検査は行わず、未定義、null、空文字列、JWEトークン（5セグメント）、不正値は`false`。

#### 条件式

Variform式は包括的な制御フローを持ちませんが、以下の関数で基本的な条件分岐が可能です。

- `iif(Condition, ThenExpression, ElseExpression)`：`Condition`が`true`または非空文字列なら`ThenExpression`を返し、そうでなければ`ElseExpression`を返す。
- `coalesce(Arg1, Arg2, ...)`：最初の非空引数を返す。
- `coalesce([Element1, Element2, ...])`：配列内の最初の非空要素を返す。

#### エラー処理

Bashなどのスクリプト環境と同様に、Variform式は未バインド変数や実行時例外が発生した場合、空文字列`""`を返す設計です。

- 未バインド変数：定義されていない変数参照は空文字列として評価されます。
- 実行時例外：関数の誤用や型不一致などの例外は空文字列を返します。例：配列のインデックス範囲外。

#### 式の例

- `nth(1, tokens(clientid, '.'))`：ドット区切りのclient IDのプレフィックスを抽出。
- `strlen(username, 0, 5)`：ユーザー名の一部を抽出。
- `coalesce(regex_extract(clientid,'[0-9]+'),'vin-1000')`：正規表現でclient IDから数字を抽出。空文字列なら`'000'`を返す。
- `iif(true, "Value if true", "Value if false")`：`Value if true`を返す。
- `iif("", "Value if true", "Value if false")`：`Value if false`を返す。
- `iif("hello", "Value if true", "Value if false")`：`Value if true`を返す。
- `iif(regex_match(clientid,'^foo\.+*'),'foo','bar')`：`clientid`が`foo.`で始まるなら`foo`、そうでなければ`bar`を返す。
