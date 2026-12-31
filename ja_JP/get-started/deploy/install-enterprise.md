# EMQX Enterprise のインストール

EMQX は各リリースごとに対応する Docker イメージおよび各種オペレーティングシステムやプラットフォーム向けのインストールパッケージを公開しています。ダウンロードは[こちら](https://www.emqx.com/en/try?product=enterprise)から可能です。

:::tip

上記のデプロイ方法に加えて、IoT 向けのフルマネージド MQTT サービスである[EMQX Cloud](https://www.emqx.com/en/cloud)もぜひお試しください。MQTT サービスの開始や IoT デバイスのクラウド接続にあたって、インフラのメンテナンスは不要で、[アカウント登録](https://accounts.emqx.com/signup?continue=https://cloud-intl.emqx.com/console/)のみでご利用いただけます。
:::

## 新規 Linux ホストへのクイックインストール

このスクリプトは EMQX リポジトリを追加せずに DEB または RPM パッケージをインストールします。APT や DNF でのアップデート管理を行う場合はスクリプトを使わず、[Debian](./install-debian.md)、[Ubuntu](./install-ubuntu.md)、[RHEL および Amazon Linux](./install-rhel.md) 向けの署名付きリポジトリの手順に従ってください。すでに EMQX がインストールされている場合、スクリプトは停止します。アップグレードは[アップグレード手順](./rolling-upgrades.md)をご参照ください。

対応する Linux ホストでは Bash、`curl`、および root または `sudo` 権限が必要です。スクリプトは OS と CPU アーキテクチャを検出し、SHA-256 チェックサムを検証してからパッケージをインストールします。

1. EMQX Enterprise `@EE_VERSION@` をインストールします。

   ```bash
   curl -fsSL https://packages.emqx.io/repo/install.sh | EMQX_VERSION=@EE_VERSION@ bash
   ```

2. EMQX を起動し、ノードが稼働していることを確認します。

   ```bash
   sudo systemctl start emqx
   sudo emqx ctl status
   ```

## その他のインストール方法

**[Docker を使ったインストール](./install-docker.md)**

公式 Docker イメージを使用して EMQX Enterprise をインストールおよび実行し、Docker Compose で EMQX クラスターを構築します。

**[Debian へのインストール](./install-debian.md)**

APT を使用するか、Debian 向けの DEB または `.tar.gz` パッケージをダウンロードします。

**[Ubuntu へのインストール](./install-ubuntu.md)**

APT を使用するか、Ubuntu 向けの DEB または `.tar.gz` パッケージをダウンロードします。

**[CentOS/RHEL へのインストール](./install-rhel.md)**

DNF を使用するか、RHEL 互換システムおよび Amazon Linux 2023 向けの RPM または `.tar.gz` パッケージをダウンロードします。

**[macOS へのインストール](./install-macOS.md)**

zip パッケージを使って macOS に EMQX Enterprise をインストールします。

**[Kubernetes へのデプロイ](https://docs.emqx.com/en/emqx-operator/latest/getting-started/getting-started.html)**

EMQX Operator を使用して EMQX Enterprise をデプロイします。

**[ライセンスの取り扱い](./license.md)**

EMQX Enterprise のライセンス申請、更新および設定方法について説明します。

## AI アシスタントを使った EMQX Enterprise のインストール

ChatGPT や Codex の `emqx-enterprise-installer` スキルを使うと、セルフマネージド EMQX Enterprise のデプロイをステップごとに案内します。アシスタントは対象の EMQX バージョン、OS、CPU アーキテクチャ、インストール方法に応じて案内内容を調整します。Docker または Linux パッケージ（DEB または RPM）でのデプロイの場合、対象リリースの公式ドキュメントを参照し、パッケージやイメージの選択、初回起動前の EMQX 設定、ライセンス確認、インストール検証を支援します。

1. [EMQX ドキュメントリポジトリ](https://github.com/emqx/emqx-docs) をダウンロードまたはクローンし、`agent-skills/emqx-enterprise-installer` フォルダを探します。
2. スキルを AI アシスタントに追加します。
   - ChatGPT では、ワークスペースでスキルのアップロードが許可されている場合、**Plugins** -> **Skills** -> **Add** -> **Upload from your computer** から `emqx-enterprise-installer` をアップロードします。ZIP アーカイブを使う場合は、アーカイブのルートに `SKILL.md` を配置してください。詳細は[ChatGPT のスキル](https://help.openai.com/en/articles/20001066-skills-in-chatgpt)をご覧ください。
   - Codex では、`emqx-enterprise-installer` フォルダ全体を `~/.agents/skills/` にコピーします。詳細は[Codex のローカルスキル読み込み場所](https://learn.chatgpt.com/docs/build-skills#where-codex-loads-local-skills)をご参照ください。
3. チャットでスキルピッカーから `emqx-enterprise-installer` を選択し、以下のプロンプトを貼り付けます。デプロイに合わせて EMQX バージョン、OS、CPU アーキテクチャ、インストール方法を調整してください。

   > Ubuntu 24.04（ARM64）上の Docker で EMQX Enterprise 6.3.3 のシングルノードを起動し、正常に起動したことを確認するコマンドを教えてください。
