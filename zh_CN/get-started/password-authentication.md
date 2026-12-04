---
description: "在本地 EMQX 上配置用户名密码认证，验证哪些 MQTT 连接会成功或被拒绝。"
---

# 使用用户名和密码认证

在快速开始中的本地 EMQX 节点上创建 MQTT 用户，确认凭据正确时可以连接，凭据错误或缺失时会被拒绝。保留该账户，以便继续[控制主题访问权限](topic-permissions.md)。

## 前提条件

完成[了解 MQTT QoS](qos.md)，保持[快速开始的测试节点](quick-start.md)运行，且映射的端口均绑定到 `127.0.0.1`。打开 [EMQX Dashboard](http://127.0.0.1:18083)，保留管理员访问权限。如果尚未完成首次登录和密码修改，请按快速开始中的步骤操作。

在本机运行 MQTTX CLI。测试使用 MQTT over TCP 和 MQTT 5.0，连接到 `127.0.0.1:1883`。如果更改过 MQTT 主机端口，请替换 `1883`。仅在此临时回环测试中使用未加密连接传输凭据。远程连接请使用 TLS。

更改认证配置前，关闭之前的测试客户端。仅在此临时节点上执行练习，并确认其他认证器无法接受该测试用户。MQTT 用户账户、Dashboard 管理员和 API 密钥分别用于不同的访问场景。

<!-- include: ../develop/authentication/built-in-database.md#创建认证器 -->

<!-- include: ../develop/authentication/built-in-database.md#添加-mqtt-用户 -->

<!-- include: ../develop/authentication/built-in-database.md#验证连接成功和拒绝的情况 -->

## 下一步

断开测试客户端，保留认证器、普通用户 `mqtt-user` 及其密码。接下来，[控制主题访问权限](topic-permissions.md)。

此后，客户端必须在连接时提供 MQTT 凭据。沿用快速开始或 MQTT 入门练习中的命令时，需添加凭据选项。

完成练习后，按快速开始中的[清理步骤](quick-start.md#清理环境)移除临时容器。移除容器会删除其中的用户、规则和其他数据。有关创建用户、密码迁移和连接失败的排查，请参见[使用内置数据库认证 MQTT 客户端](../develop/authentication/built-in-database.md)。
