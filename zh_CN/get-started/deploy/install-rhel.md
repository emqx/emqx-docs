# 在 CentOS/RHEL 上安装 EMQX

本页将指导您如何在 CentOS/RHEL 系统中下载安装并启动 EMQX。

支持的 CentOS/RHEL 版本：

- Amazon Linux 2023
- Amazon Linux 2
- Rocky Linux 10 (RHEL 10)（从 EMQX 5.10.5 开始）
- CentOS 7（RHEL 7，仅支持 x86_64）
- Rocky Linux 9 (RHEL 9)
- Rocky Linux 8 (RHEL 8)

下文将介绍如何从官方下载页面下载最新版 EMQX。如希望在其他系统中进行安装或希望安装其他版本，可前往 [EMQX 企业版下载页面](https://www.emqx.com/zh/downloads-and-install/enterprise)获取详细安装信息。

## 通过 rpm 安装

1. 前往官方下载页面，选择 [CentOS/RHEL 页签](https://www.emqx.com/zh/downloads-and-install/enterprise?os=RHEL)。
2. 选择要安装的 EMQX 版本，在**安装包类型**中根据目标 RHEL 兼容发行版版本和 CPU 架构选择对应的 `rpm` 安装包。
3. 点击下方的下载链接。您也可以参照命令行指导步骤进行下载与安装。

### 启动 EMQX

启动为一个 systemd 服务：

```bash
sudo systemctl start emqx
```

### 卸载 EMQX

安装完成后，可通过如下命令卸载 EMQX：

```shell
sudo yum remove emqx
```

## 通过 tar.gz 安装


1. 前往官方下载页面，选择 [CentOS/RHEL 页签](https://www.emqx.com/zh/downloads-and-install/enterprise?os=RHEL)。
2. 选择要安装的 EMQX 版本，在**安装包类型**中根据目标 RHEL 兼容发行版版本和 CPU 架构选择对应的 `tar.gz` 安装包。
3. 点击下方的下载链接。您也可以参照命令行指导步骤进行下载与安装。

### 启动 EMQX

安装完成后，可通过如下命令启动 EMQX。

```
./emqx/bin/emqx foreground
```
