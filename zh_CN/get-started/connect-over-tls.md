---
description: "使用 MQTTX CLI 连接已配置的 TLS 监听器，验证服务端证书和 MQTT 消息投递。"
next: false
---

# 通过 TLS 连接

连接已配置的 MQTT TLS 监听器，验证服务端证书并测试消息收发。TLS 保护传输链路。客户端仍需提供监听器要求的 MQTT 凭据，并具备相应的主题权限。

这是可选练习。如果已有可用的 TLS 端点，可以继续完成本页。也可以直接阅读 [MQTT 基础](../develop/mqtt/basics.md)，回顾已完成的连接、消息收发和访问控制练习。

## 准备 TLS 端点

快速开始中的 Docker 命令只映射了 `1883` 和 `18083`。本练习还需要映射端口 `8883`，并准备下文使用的证书文件。

Docker 在创建容器时设置端口映射。要新增 `8883`，需要重新创建容器，重启现有容器无法增加映射。新容器不会自动继承原容器中的 MQTT 账户或授权规则。请在确定数据挂载和配置方案前保留现有学习节点，或另建一个具有独立凭据的 TLS 测试部署。有关持久化数据和端口映射，请参见 [Docker 部署指南](deploy/install-docker.md)。

运行客户端命令前，请准备：

- 一个可访问的 TLS 监听器，已配置服务端证书及匹配的私钥。
- 本机可读取的 CA 证书包，用于验证服务端证书。
- 服务端证书的主题备用名称（SAN）所涵盖的主机名或 IP 地址。
- 服务端认可的 MQTT 凭据，以及在 `docs/tls` 上发布和订阅的权限。

如需原样运行本地示例中的命令，请确认可通过 `127.0.0.1:8883` 访问监听器，服务端证书涵盖 IP 地址 `127.0.0.1`，并将 CA 证书包命名为 `rootCA.crt`，放在终端当前目录。使用 IPv4 回环地址可与 Docker 端口映射保持一致，而 `localhost` 可能解析为 IPv6 地址 `::1`。如果使用其他部署，请根据管理员提供的信息替换主机、端口和 CA 文件路径。

如果需要自行准备端点，请先[创建测试证书](../develop/tls/certificates.md#创建私有测试-ca)，再[配置 TLS 监听器](../develop/tls/enable.md#启用单向-tls-认证)。使用 Docker 时，还需满足[容器网络和证书文件的前提条件](../develop/tls/enable.md#前提条件)。准备好监听器和 CA 证书包后再返回本页。也可跳过 TLS 设置，继续阅读 [MQTT 基础](../develop/mqtt/basics.md)。

## 保留认证与授权设置

如果沿用前面练习的节点，请保留 `mqtt-user` 账户。先[恢复本地练习环境的授权策略](topic-permissions.md#恢复本地练习环境的授权策略)，确保该账户可以访问 `docs/tls)。

对于这个已启用认证的本地节点，请在下文**两条客户端命令中都加入** `-u mqtt-user -P 'Example-only-password!'`。这是前面练习创建的临时凭据。如果使用其他节点，请按该节点的配置提供凭据，并确认其主题授权策略。本地测试账户不会自动同步到其他节点。

<!-- include: ../develop/tls/enable.md#验证消息收发 -->

<!-- include: ../develop/tls/enable.md#排查和清理 -->

## 下一步

阅读 [MQTT 基础](../develop/mqtt/basics.md)和 [MQTT 核心概念](messaging/mqtt-concepts.md)，进一步了解 MQTT 连接和会话。

如果还需要配置客户端证书，请参见[启用双向 TLS 认证](../develop/tls/enable.md#启用双向-tls-认证)。学完后，按[快速开始中的清理步骤](quick-start.md#清理环境)移除临时节点。
