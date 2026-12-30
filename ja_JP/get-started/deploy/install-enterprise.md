# EMQX Enterprise のインストール

EMQX は各リリースごとに対応する Docker イメージおよび各種オペレーティングシステムやプラットフォーム向けのインストールパッケージを公開しています。ダウンロードは[こちら](https://www.emqx.com/en/try?product=enterprise)から可能です。

:::tip

上記のデプロイ方法に加えて、完全マネージド型の IoT 向け MQTT サービスである[EMQX Cloud](https://www.emqx.com/en/cloud)もぜひお試しください。MQTT サービスの開始や IoT デバイスのクラウド接続にあたり、インフラのメンテナンスは不要で、[アカウント登録](https://accounts.emqx.com/signup?continue=https://cloud-intl.emqx.com/console/)のみでご利用いただけます。
:::

以下のページでは EMQX Enterprise のインストール手順を説明しています。

**[Docker を使ったインストール](./install-docker.md)**

公式 Docker イメージを使用して EMQX Enterprise をインストールおよび起動し、Docker Compose で EMQX クラスターを構築します。

**[Debian へのインストール](./install-debian.md)**

Debian システムに deb および tar.gz パッケージで EMQX Enterprise をインストールします。

**[Ubuntu へのインストール](./install-ubuntu.md)**

Ubuntu システムに deb および tar.gz パッケージで EMQX Enterprise をインストールします。

**[CentOS/RHEL へのインストール](./install-rhel.md)**

CentOS/RHEL システムに rpm および tar.gz パッケージで EMQX Enterprise をインストールします。

**[macOS へのインストール](./install-macOS.md)**

macOS に zip パッケージで EMQX Enterprise をインストールします。

**[Kubernetes へのデプロイ](https://docs.emqx.com/en/emqx-operator/latest/getting-started/getting-started.html)**

EMQX Operator を使用して EMQX Enterprise をデプロイします。

**[ライセンスの取り扱い](./license.md)**

EMQX Enterprise のライセンス申請、更新および設定方法について説明します。

## AI アシスタントを使った EMQX Enterprise のインストール

ChatGPT または Codex の `emqx-enterprise-installer` スキルを利用すると、セルフマネージドの EMQX Enterprise を段階的にデプロイするためのガイダンスを受けられます。アシスタントは対象の EMQX バージョン、OS、CPU アーキテクチャ、インストール方法に合わせて案内をカスタマイズします。Docker や Linux パッケージ（DEB または RPM）でのデプロイの場合、対象リリースの公式ドキュメントを参照し、パッケージやイメージの選択、初回起動前の設定、ライセンス確認、インストール検証をサポートします。

1. [EMQX ドキュメントリポジトリ](https://github.com/emqx/emqx-docs)をダウンロードまたはクローンし、`agent-skills/emqx-enterprise-installer` フォルダを探します。
2. スキルを AI アシスタントに追加します。
   - ChatGPT では、ワークスペースでスキルのアップロードが許可されている場合、**Plugins** -> **Skills** -> **Add** -> **Upload from your computer** から `emqx-enterprise-installer` をアップロードします。ZIP アーカイブを使う場合は、アーカイブのルートに `SKILL.md` を配置してください。詳細は[ChatGPT のスキルについて](https://help.openai.com/en/articles/20001066-skills-in-chatgpt)をご覧ください。
   - Codex では、`emqx-enterprise-installer` フォルダ全体を `~/.agents/skills/` にコピーします。詳細は[Codex がローカルスキルを読み込む場所](https://learn.chatgpt.com/docs/build-skills#where-codex-loads-local-skills)をご参照ください。
3. チャット画面でスキルピッカーから `emqx-enterprise-installer` を選択し、以下のプロンプトを貼り付けます。EMQX のバージョン、OS、CPU アーキテクチャ、インストール方法はデプロイ環境に合わせて調整してください。

   > Ubuntu 24.04（ARM64）上の Docker で EMQX Enterprise 6.3.3 のシングルノードを起動し、正常に起動したことを確認するコマンドを教えてください。
