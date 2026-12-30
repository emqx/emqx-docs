---
description: "在本地启动 EMQX 企业版，使用 MQTT 客户端发布并接收一条消息。"
prev: false
---

# 快速开始：发送第一条 MQTT 消息

在本地启动 EMQX 企业版，用一个 MQTT 客户端发布消息，再用另一个客户端接收消息。

验证环境为 EMQX 企业版 6.3.1、Docker Engine 29.7.2 和 MQTTX CLI 1.13.0。测试使用 macOS 上的 Linux ARM64 容器。

## 前提条件

- 本机 Docker 可以运行 Linux 容器，且 Docker Engine 为 28 或更高版本。运行 `docker version` 查看 Server 版本。
- 安装 [MQTTX CLI 1.13.0](https://github.com/emqx/MQTTX/releases/tag/v1.13.0)。下载适用于你的操作系统和架构的 `mqttx-cli` 二进制文件，按[安装指南](https://mqttx.app/zh/docs/cli/downloading-and-installation)将其所在目录加入 PATH，然后运行 `mqttx --version` 验证安装。
- 准备两个终端窗口，并确认端口 `1883` 和 `18083` 可用。

安装包包含单节点社区许可证。部署到生产环境前，请查看[许可证条款和限制](deploy/license.md)。本教程使用一次性的 Docker 环境。若通过软件包或 Kubernetes 部署，请参见[选择部署方式](deploy/install-enterprise.md)。

::: warning 仅用于本地试用
此临时节点使用 `legacy` 安全配置，允许 MQTT 客户端在不提供凭据的情况下连接。映射的端口仅绑定到 `127.0.0.1`。在允许其他计算机访问前，请完成[安全检查清单](../guides/access-control/security-checklist.md)中的检查。
:::

在本机终端中运行以下命令。

## 启动 EMQX

在终端 1 运行：

```bash
docker run -d --name emqx-quickstart --hostname quickstart.emqx.local -e EMQX_NODE_NAME=emqx@quickstart.emqx.local -e EMQX_SECURITY_PROFILE=legacy -p 127.0.0.1:1883:1883 -p 127.0.0.1:18083:18083 emqx/emqx-enterprise:6.3.1
```

Docker 会按需下载镜像，启动容器并输出容器 ID。检查 EMQX 是否已启动：

```bash
docker exec emqx-quickstart emqx ctl status
```

确认输出显示节点 `emqx@quickstart.emqx.local` 已启动。如果节点仍在启动，等待几秒后重新检查。如果启动失败，运行 `docker logs --tail 100 emqx-quickstart` 查看日志。

## 订阅主题

在终端 1 启动订阅客户端，等待 `emqx/quickstart` 上的消息：

```bash
mqttx sub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i emqx-quickstart-sub -t emqx/quickstart
```

看到 `Subscribed to emqx/quickstart` 后，保持终端 1 运行。

## 发布并接收消息

在终端 2 向同一主题发布消息：

```bash
mqttx pub -h 127.0.0.1 -p 1883 -l mqtt -V 5.0 -i emqx-quickstart-pub -t emqx/quickstart -m hello-emqx-001
```

返回终端 1。收到的消息应显示主题 `emqx/quickstart`，正文如下：

```text
hello-emqx-001
```

这条消息已经通过本地 EMQX 服务端送达订阅者。可以再发送一条内容不同的消息，确认终端 1 显示新的正文。

接下来，可以用同一个本地服务端[连接客户端](connect-client.md)，了解并验证连接参数，再进一步练习[发布和订阅消息](publish-subscribe.md)。

## 可选：打开 Dashboard

打开 [EMQX Dashboard](http://127.0.0.1:18083)，使用用户名 `admin` 和密码 `public` 登录，并按提示修改密码。通过 [Dashboard](../guides/dashboard/introduction.md) 可以查看客户端、订阅和服务端活动。有关连接数、主题、订阅及消息指标，请参见[集群概览](../guides/dashboard/dashboard.md#集群概览)。

## 未收到消息时如何排查

| 现象 | 排查方法 |
| --- | --- |
| 显示 `Connection refused` 或反复重连 | 运行 `docker ps -a --filter name=emqx-quickstart` 检查容器状态。如果容器正在运行，执行 `docker exec emqx-quickstart emqx ctl status` 并等待节点启动。如果启动失败，运行 `docker logs --tail 100 emqx-quickstart` 查看日志。 |
| 已连接，但未收到消息 | 保持终端 1 运行，等到显示 `Subscribed to emqx/quickstart` 后再从终端 2 发布。确认两个 MQTTX 命令都使用 `-h 127.0.0.1`、`-p 1883`（或你设置的 MQTT 主机端口）和 `-t emqx/quickstart`，并分别通过 `-i` 指定不同的客户端 ID `emqx-quickstart-sub` 和 `emqx-quickstart-pub`。 |
| Docker 报告端口或容器名称冲突 | 根据报错找到冲突的端口或名称。端口冲突时，更换主机端口，保留 `127.0.0.1` 和容器端口，并更新 MQTTX 的 `-p` 或 Dashboard 的访问地址。名称冲突时，更换 `--name` 的值，并在后续 Docker 命令中使用该名称。只有确认现有容器是自己的临时测试容器且其数据已不再需要时，才移除该容器。详见[清理环境](#清理环境)。 |

## 清理环境

如果要继续[连接客户端](connect-client.md)，请停止订阅者并保持 EMQX 运行。完成所有练习后再清理。如果已移除容器，请按[启动 EMQX](#启动-emqx) 重新启动。新容器不会包含之前的数据。

在终端 1 按 Ctrl+C 停止订阅者。完成练习后，停止并移除 `emqx-quickstart` 容器。移除容器会删除其中的数据以及挂载的匿名卷：

```bash
docker stop emqx-quickstart
```

```bash
docker rm -v emqx-quickstart
```

如需保留部署数据，请参见 [Docker 部署指南](deploy/install-docker.md)。

## 下一步

- [连接客户端](connect-client.md)，了解连接设置，然后[发布和订阅消息](publish-subscribe.md)，练习使用主题和 QoS 并验证消息投递。
- [连接应用](../develop/connect-emqx/introduction.md)，了解如何使用 MQTT 客户端库。
- 在接入设备前，先了解[认证方式](../develop/authentication/index.md)、[配置用户名和密码](password-authentication.md)并[设置主题访问权限](topic-permissions.md)。
- [将消息写入 PostgreSQL](../develop/data-integration/data-bridge-pgsql.md)，并在数据库中验证结果。
- 使用 [MQTTX Desktop 或 WebSocket 客户端](../develop/clients/test-clients.md)测试。如仍有问题，请[获取技术支持](support/technical-support.md)。
