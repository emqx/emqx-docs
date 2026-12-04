---
description: "比较 MQTT QoS 等级，了解消息确认的范围以及如何验证应用处理结果。"
---

# 了解 MQTT QoS

可以根据每次消息传递的需求选择服务质量（QoS）等级。[发布和订阅消息](publish-subscribe.md)的示例将发布和订阅 QoS 均设为 1。下表说明各等级适用的场景。

<!-- include: ../develop/mqtt/basics.md#服务质量-qos -->

## 如何解读测试结果

上一节通过核对订阅者收到的消息正文来确认投递。改用其他 QoS 等级时，也应执行同样的检查。发布者收到的确认只反映发布端的 MQTT 交互，无法说明接收方应用是否已处理消息。

## 下一步

你可以继续[使用用户名和密码认证](password-authentication.md)，让 EMQX 验证客户端身份。

有关消息投递、会话设置及其他 MQTT 功能，请参见 [MQTT 消息功能](messaging/introduction.md)。完成练习后，请[清理测试环境](quick-start.md#清理环境)。
