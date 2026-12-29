---
title: 使用 EMQX 和火山引擎 RTC 构建实时语音智能体
---

<span id="使用-emqx-火山引擎-rtc-构建实时语音智能体"></span>

# 使用 EMQX 和火山引擎 RTC 构建语音智能体

运行 EMQX 陪伴助手示例，与浏览器中的智能玩偶对话，并通过 MCP over MQTT 调用设备工具，观察音量或表情变化。火山引擎 RTC 负责传输音频，ASR 和 TTS 负责语音识别和合成，CustomLLM 智能体负责调用模型和工具。

本文适用于 EMQX Enterprise 6.3.4。示例使用 `mcp-ai-companion-demo` 的提交 `58f15579ad0b7018383717d4c805e54de798f7ce` 和火山引擎 `2024-12-01` 版 API。外部服务可能产生费用。容器启动后，还需分别验证语音对话和设备控制。

观看[演示视频](https://www.bilibili.com/video/BV1P2WTzBEu4/)了解 Demo 完整效果。

<span id="_1-docker-环境"></span><span id="_2-mqtt-broker"></span><span id="_3-llm-api-key"></span><span id="开通阿里云百炼"></span><span id="创建-api-key"></span><span id="_4-火山引擎凭证"></span><span id="权限配置"></span><span id="快速获取参数"></span><span id="_5-网络要求"></span><span id="before-you-begin"></span>

<span id="前置准备"></span>

## 前提条件

准备 Git、支持 Compose 的 Docker 环境，以及可使用麦克风和扬声器的浏览器。

| 服务 | 要求 |
| --- | --- |
| EMQX | `app` 容器能通过 MQTT 连接，浏览器能通过 WebSocket 连接。可[自行安装 EMQX](../../../../get-started/deploy/install-enterprise.md)或使用 [EMQX Cloud](https://docs.emqx.com/zh/cloud/latest/)。 |
| 模型推理 | 可调用 `qwen-flash` 的阿里云百炼 API Key，或兼容 OpenAI API 的服务地址、密钥和模型名称。 |
| 火山引擎 RTC | RTC 应用 ID、应用密钥和 API 签名凭证。 |
| 语音服务 | 已开通的 ASR 和 TTS 应用、TTS Token 及与音色匹配的资源。 |
| 服务权限 | 完成跨服务授权并授予启动和停止语音任务的权限。 |
| 回调入口 | 将以 `/chat-stream` 结尾的公网 HTTPS 地址转发至 `app`，关闭 SSE 响应缓冲。 |

在[阿里云百炼控制台](https://bailian.console.aliyun.com/#/api-key)创建模型密钥。在火山引擎控制台开通 [RTC](https://console.volcengine.com/rtc) 和[语音服务](https://console.volcengine.com/speech/app)，由主账号完成[跨服务授权](https://console.volcengine.com/rtc/aigc/iam)，并在[密钥管理](https://console.volcengine.com/iam/keymanage/)获取签名凭证。使用子账号时还需授予相应的 API 权限。详见[实时对话式 AI 前提条件](https://www.volcengine.com/docs/6348/1315561)。

在 [RTC 应用列表](https://console.volcengine.com/rtc/aigc/listRTC)中获取 AppId 和 AppKey。在语音控制台开通流式语音识别和语音合成，记录各自的应用 ID、TTS Token 及所选音色对应的资源 ID。也可以运行[火山引擎官方演示](https://console.volcengine.com/rtc/aigc/run)，对照其中的 API 配置核对参数。

请使用专用测试账号和 Broker。示例代理可签发房间 Token 和代签 API 请求，但未验证调用方身份。本教程仅在本机开放代理。多人使用时，请在代理前增加身份认证和房间、设备访问授权。

<span id="架构概览"></span><span id="组件说明"></span><span id="通信流程"></span><span id="快速教程-10-分钟语音交互-设备控制演示"></span><span id="步骤-1-获取代码"></span>

## 1. 获取示例代码

在 Docker 主机的新目录中运行以下命令。

```bash
git clone --branch volcengine/rtc https://github.com/emqx/mcp-ai-companion-demo.git
cd mcp-ai-companion-demo
git checkout 58f15579ad0b7018383717d4c805e54de798f7ce
cp app/.env.example app/.env
cp volc-server/.env.example volc-server/.env
chmod 600 app/.env volc-server/.env
printf '%s\n' '.env' '.env.*' 'uploads/' >> app/.dockerignore
```

构建前，请确认 `app/.dockerignore` 已排除环境变量文件和上传目录，避免将密钥或照片打包进镜像。Compose 在运行时通过 `env_file` 加载 `app/.env`。

| Compose 服务 | 主机访问地址 | 职责 |
| --- | --- | --- |
| `web` | `http://localhost:8080` | 模拟设备和 MCP 服务器，容器内 HTTP 端口为 `80`。 |
| `app` | `http://localhost:8081/chat-stream` | 处理 CustomLLM 回调、请求模型推理，作为 MCP 客户端调用工具。 |
| `volc-server` | `http://localhost:3002` | 生成 RTC Token，签名并转发火山引擎 API 请求。 |

音频在浏览器和火山引擎之间传输。火山引擎回调智能体，智能体通过 EMQX 调用浏览器中的设备工具。

确保容器名 `mcp-web`、`mcp-app`、`mcp-volc-server` 和相应端口未被占用。修改 `docker/docker-compose.web-volc.yml`，将三个服务的端口映射分别设为 `127.0.0.1:8080:80`、`127.0.0.1:8081:8081` 和 `127.0.0.1:3002:3002`。在同一主机上配置 HTTPS 入口，仅转发至 `app` 的本地回调接口。

```mermaid
sequenceDiagram
    participant B as 浏览器
    participant P as volc-server
    participant R as Volcengine RTC
    participant A as app
    participant M as EMQX
    B->>P: POST /getScenes
    P-->>B: RTC Token
    B->>R: 加入房间并发布音频
    B->>P: StartVoiceChat
    P->>R: 签名后调用 StartVoiceChat
    R->>A: POST /chat-stream
    A->>M: 调用 MCP 工具
    M->>B: 调用 MCP 工具
    B-->>M: 工具结果
    M-->>A: 工具结果
    A-->>R: SSE
    R-->>B: 合成语音
```

<span id="使用其他模型服务-可选"></span><span id="步骤-2-配置环境变量"></span><span id="_2-1-配置-app-服务-ai-agent-后端"></span>

## 2. 配置智能体和 MQTT 连接

编辑 `app/.env`，替换示例值。

```dotenv
DASHSCOPE_API_KEY=replace-with-model-service-key
LLM_MODEL=qwen-flash
CUSTOM_LLM_API_KEY=replace-with-a-random-callback-secret
MQTT_BROKER_HOST=emqx.example.com
MQTT_BROKER_PORT=1883
MQTT_USERNAME=voice-demo-agent
MQTT_PASSWORD=replace-with-agent-mqtt-password
PHOTO_UPLOAD_DIR=uploads
```

使用 `openssl rand -hex 32` 在本地生成随机回调密钥。下一步将 `VOLC_LLM_API_KEY` 设为相同的值。请勿将密钥文件提交到代码库。

`MQTT_BROKER_HOST` 由 `app` 容器解析。使用 Docker Desktop 时，可通过 `host.docker.internal` 访问宿主机上的 EMQX。在 Linux 上，请使用容器可达的地址或显式配置 `host-gateway` 映射。容器中的 `localhost` 指向容器自身。

使用其他兼容的模型服务时，在 `app/.env` 设置 `LLM_API_BASE`、`LLM_API_KEY` 和 `LLM_MODEL`。`LLM_API_KEY` 优先于 `DASHSCOPE_API_KEY`。请确认服务支持所选模型及工具调用。这些设置不会修改火山引擎语音服务。拍照识别还需视觉模型，建议先测试音量或表情控制。

<span id="_2-2-配置-volc-server-服务-火山引擎代理"></span><span id="_2-3-配置-web-服务-前端-ui"></span><span id="配置关系汇总"></span>

## 3. 配置火山引擎和回调地址

编辑 `volc-server/.env`。

```dotenv
VOLC_ACCESS_KEY_ID=replace-with-access-key-id
VOLC_SECRET_KEY=replace-with-signing-secret
VOLC_RTC_APP_ID=replace-with-rtc-app-id
VOLC_RTC_APP_KEY=replace-with-rtc-app-key
VOLC_ASR_APP_ID=replace-with-asr-app-id
VOLC_TTS_APP_ID=replace-with-tts-app-id
VOLC_TTS_APP_TOKEN=replace-with-tts-token
VOLC_TTS_RESOURCE_ID=replace-with-resource-for-selected-voice
VOLC_LLM_URL=https://voice-demo.example.com/chat-stream
VOLC_LLM_API_KEY=replace-with-the-same-random-callback-secret
```

火山引擎云服务需要访问 `VOLC_LLM_URL`，因此不能使用 `http://app:8081/chat-stream` 或 `localhost`。请配置公网可达的 HTTPS 地址和完整有效的证书链，确保代理实时转发流式响应和最后的 `data: [DONE]` 事件。

服务凭证、模型密钥和签名密钥均应保存在服务端。`app` 与 `volc-server` 只需共享 CustomLLM 回调密钥，用于验证入站请求。模型密钥用于向模型服务发起请求。

在 `volc-server/src/config.ts` 中确认 `llmConfig.Mode` 为 `CustomLLM`，并检查 ASR 和 TTS 设置。音色和资源必须与账号开通的服务匹配。详见[配置说明](api.md#configure-asr-tts-and-the-model)。

浏览器代理地址在构建时确定。本地运行时保留 `http://localhost:3002`。远程部署时，在构建前将 `VITE_AIGC_PROXY_HOST` 设为浏览器可访问且启用认证的 HTTPS 代理地址。HTTPS 页面需通过 WSS 连接 EMQX。

<span id="步骤-3-启动服务"></span><span id="_4-1-访问-web-ui"></span><span id="_4-2-配置-mqtt-连接-首次使用"></span>

## 4. 启动服务

在示例仓库根目录运行以下命令。

```bash
docker compose -f docker/docker-compose.web-volc.yml up --build -d
docker compose -f docker/docker-compose.web-volc.yml ps
docker compose -f docker/docker-compose.web-volc.yml logs --tail=100 app volc-server
```

打开 `http://localhost:8080`，进入设备设置，配置 EMQX WebSocket 连接。例如，浏览器和 EMQX 在同一主机时使用 `ws://localhost:8083/mqtt`。填入设备的 MQTT 凭证，点击**保存**，再点击**确认**。页面自动刷新并连接到 EMQX。

浏览器和 `app` 容器可使用不同地址连接同一个 Broker。浏览器使用 WS 或 WSS 端口。设备 ID 以 `web-ui-hardware-controller/` 开头，智能体必须通过 MCP over MQTT 发现同一设备。

<span id="步骤-4-功能验证"></span><span id="_4-3-开始语音交互"></span><span id="_4-4-成功验证指标"></span><span id="_4-5-部分功能测试"></span>

## 5. 验证语音对话和设备控制

1. 点击麦克风按钮并授予录音权限。
2. 说“你好”，确认能看到语音识别结果并听到回复。仅加入房间无法验证语音对话。
3. 说“把音量调到 50%”，确认界面音量发生变化，智能体收到工具返回的结果。
4. 如果启用了表情工具，请要求玩偶切换表情，确认目标设备的表情发生变化。
5. [可选] 授予摄像头权限，用不涉及隐私的物品测试拍照。拍照成功并不代表照片已上传或识别。

   默认 Web 服务不会将照片请求转发到 `app`。如需验证识别结果，请在 Web 反向代理中将 `/api/upload` 和 `/api/download/{file_id}` 转发至 `app:8081`。对上传请求进行身份验证，并为模型提供有时限的受保护下载链接。请勿直接公开示例接口。在 `app/.env` 中配置有权调用 `qwen-vl-plus` 的百炼 `DASHSCOPE_API_KEY`，重新创建 `app` 容器。视觉工具不使用 `LLM_API_KEY`。

如果公网回调尚未接通，仍可检查界面、MQTT 连接及本地模型和工具接口，但无法验证完整的 RTC 对话。直接请求 `/chat-stream` 可能产生模型费用或触发设备操作，请使用隔离环境和受控的测试请求。

<span id="llm-配置"></span>

## 使用方舟直接进行语音对话

在[方舟控制台](https://console.volcengine.com/ark)创建推理接入点并复制其 ID。

如果只需验证语音对话，请在 `volc-server/src/config.ts` 中替换 `runtimeConfig` 内的 `llmConfig` 对象。

```typescript
llmConfig: {
  Mode: 'ArkV3',
  EndpointId: 'replace-with-ark-endpoint-id',
  SystemMessage: 'You are a concise voice assistant.',
  HistoryLength: 5,
},
```

请保留示例中的字段大小写。若已启动全部服务，请先在浏览器中停止会话，确认 `StopVoiceChat` 成功后再停止 `app`。仅指定 `volc-server` 和 `web` 启动服务不会停止已运行的 `app`。

```bash
docker compose -f docker/docker-compose.web-volc.yml stop app
docker compose -f docker/docker-compose.web-volc.yml up --build -d volc-server web
```

该模式绕过 CustomLLM 智能体和 MCP 工具。重新测试设备控制前，请恢复 `CustomLLM` 配置并启动全部服务。

<span id="常见问题与排查"></span><span id="常见问题"></span><span id="服务启动问题"></span><span id="火山引擎服务问题"></span><span id="llm-请求问题"></span><span id="mcp-工具调用问题"></span><span id="mqtt-连接问题"></span><span id="日志查看"></span><span id="troubleshoot-by-checkpoint"></span>

## 排查问题

| 现象 | 检查项 | 恢复标志 |
| --- | --- | --- |
| 容器启动失败 | 端口、容器名冲突和 `.env` 文件 | 三个服务均在运行 |
| 浏览器无法访问代理 | `VITE_AIGC_PROXY_HOST`、映射端口、HTTPS 页面是否混用 HTTP | `/getScenes` 返回配置的场景 |
| 浏览器无法连接 EMQX | WS/WSS 监听器、`/mqtt` 路径、设备凭证和授权 | 设备连接成功，发布 MCP 在线状态 |
| 智能体找不到工具 | 容器到 Broker 的网络、凭证、服务发现和设备 ID | 工具列表包含目标设备的工具 |
| 语音一直处于准备状态 | API 错误、权限、服务开通状态、配额和模型资源 | 目标房间和任务的 StartVoiceChat 调用成功 |
| 回调被拒绝或不可达 | 两端密钥、含 `/chat-stream` 的公网地址、证书链和 SSE 转发 | 应用接受回调并流式返回内容 |
| 已识别语音但没有回答 | 模型凭证、访问权限、应用日志 | 回调流中收到模型回复 |
| 有文本回复但没有声音 | TTS 资源和音色、远端音频订阅、播放权限 | 目标设备播放回复 |
| 摄像头工具失败 | 浏览器权限、上传路径、视觉模型 | 拍照成功并返回识别结果 |

共享日志前请移除凭证、Token、对话文本和图像。SDK 相关问题参见[客户端排查步骤](installation-and-testing.md#troubleshoot-by-checkpoint)。

<span id="配置调整"></span><span id="端口冲突"></span><span id="启用-https-生产环境"></span><span id="单独构建镜像"></span><span id="性能优化"></span>

## 调整端口和配置 TLS

例如，要将 Web 主机端口改为 `8888`，请使用 `127.0.0.1:8888:80`，容器端口仍为 `80`。更改代理主机端口后，请更新 `VITE_AIGC_PROXY_HOST` 并重新构建 `web`。

建议在入口代理终止 TLS。如需在 `app` 中直接启用 TLS，请挂载证书和私钥，并为 Compose 插值变量 `APP_SSL_CERTFILE` 和 `APP_SSL_KEYFILE` 设置容器内路径。Compose 的 `environment` 会覆盖 `app/.env` 中的同名配置，即使插值结果为空。仅修改 `app/.env` 不会启用 TLS。`VOLC_LLM_URL` 必须保留 `/chat-stream` 路径。

如需单独构建镜像，请运行 `docker compose -f docker/docker-compose.web-volc.yml build app volc-server web`，沿用仓库中的构建上下文和参数。调整语音活动检测（VAD）、音色或模型前，请先分别测量模型推理、语音处理和 MQTT 通信延迟。

<span id="步骤-5-停止服务"></span>

## 停止服务并清理环境

先在浏览器中停止语音会话，确认当前房间和任务的 `StopVoiceChat` 请求成功。仅关闭页面或停止 Docker 可能遗留云端任务。如果浏览器丢失会话，请从代理日志中核对任务标识，调用 [StopVoiceChat](api.md#stopvoicechat)。

在仓库根目录执行以下命令。

```bash
docker compose -f docker/docker-compose.web-volc.yml down
```

移除临时 HTTPS 路由和测试凭证，删除不再使用的照片和测试配置，仅保留脱敏后的诊断记录。接下来可[接入自己的 RTC 客户端](installation-and-testing.md)或了解[语音控制硬件](scenarios/voice-control-hardware.md)。
