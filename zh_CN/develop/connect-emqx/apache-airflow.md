# 使用 Apache Airflow 处理 EMQX 数据

使用 Apache Airflow 对 EMQX 写入对象存储或数据库的 MQTT 数据执行批处理。以下两种方式均由 EMQX 规则和 Sink 写入消息，再由 Airflow DAG 读取已存储的数据。

## 前提条件

- 准备已启用数据集成的 EMQX 部署和 Airflow 3 环境。
- 确认 EMQX 可以访问存储目标，且 Airflow 工作进程也能访问该目标。为 EMQX 写入端和 Airflow 读取端分别配置凭据。
- 在负责解析或运行 DAG 的各个 Airflow 组件中安装与当前版本兼容的 Provider 和依赖。S3 示例需要 `apache-airflow-providers-amazon`、`pandas` 和 `pyarrow`。PostgreSQL 示例需要 `apache-airflow-providers-postgres`，该包依赖 Common SQL Provider。

## 从 Amazon S3 读取 MQTT 数据

适用于基于文件的批量处理和分析。

1. 参照[将 MQTT 消息写入 Amazon S3](../data-integration/s3.md)配置 S3 Sink。选择**聚合上传**和 Parquet 格式，并使 Avro Schema 与规则选出的字段一致。发布一条测试消息并等待 EMQX 上传对象。
2. 创建 ID 为 `emqx_telemetry_s3` 的 **Amazon Web Services** 连接，并授予对测试对象的 `s3:GetObject` 权限。如果 DAG 可能在对象上传前启动，还需授予目标桶的 `s3:ListBucket` 权限。否则，对象不存在时 Amazon S3 会返回 `403`，Sensor 可能直接失败。使用 S3 兼容存储时，在同一 Airflow 连接中配置端点及凭据。
3. 将以下 DAG 保存到 Airflow 的 DAG 目录。将 `BUCKET` 和 `OBJECT_KEY` 设为实际上传文件所在的存储桶和完整对象键。对象键不含桶名和 `s3://` 前缀。EMQX 聚合上传可生成多个对象键不同的文件。

```python
import logging
from io import BytesIO

import pandas as pd
import pendulum
from airflow.providers.amazon.aws.hooks.s3 import S3Hook
from airflow.providers.amazon.aws.sensors.s3 import S3KeySensor
from airflow.sdk import DAG, task

BUCKET = "your-bucket"
OBJECT_KEY = "replace-with-the-object-key-from-emqx.parquet"
AWS_CONN_ID = "emqx_telemetry_s3"

with DAG(
    dag_id="emqx_s3_telemetry",
    start_date=pendulum.datetime(2024, 1, 1, tz="UTC"),
    schedule=None,
    catchup=False,
):
    wait_for_object = S3KeySensor(
        task_id="wait_for_object",
        aws_conn_id=AWS_CONN_ID,
        bucket_name=BUCKET,
        bucket_key=OBJECT_KEY,
        timeout=300,
        poke_interval=15,
        mode="reschedule",
    )

    @task(do_xcom_push=False)
    def inspect_parquet():
        hook = S3Hook(aws_conn_id=AWS_CONN_ID)
        obj = hook.get_key(key=OBJECT_KEY, bucket_name=BUCKET)
        with obj.get()["Body"] as stream:
            data = pd.read_parquet(BytesIO(stream.read()), engine="pyarrow")
        logging.getLogger(__name__).info("Read %s rows from %s", len(data), OBJECT_KEY)

    wait_for_object >> inspect_parquet()
```

手动触发 DAG。确认 Sensor 执行成功，并在 `inspect_parquet` 的任务日志中核对行数和对象键。本例会将整个文件读入内存，请使用较小的测试对象。用于定时批处理时，应查找该时间窗口内的所有对象，并记录已处理的对象键。处理 JSON Lines 时，请使用对应的读取方式。

## 查询 PostgreSQL 中的 MQTT 数据

如果 EMQX 已将遥测数据写入数据库，且需要通过 Airflow 执行 SQL 分析，可以使用此方式。

1. 参照[将 MQTT 数据写入 PostgreSQL](../data-integration/data-bridge-pgsql.md)创建 `mqtt_messages` 表，并写入测试事件 `pg-001`。
2. 创建 ID 为 `emqx_telemetry_postgres` 的 **Postgres** 连接。填写 Airflow 可访问的主机、端口和数据库，并授予该账号对 `mqtt_messages` 的 `SELECT` 权限。
3. 将以下 DAG 保存到 Airflow 的 DAG 目录。如果使用了其他测试事件，请修改事件 ID。

```python
import pendulum
from airflow.providers.common.sql.operators.sql import SQLExecuteQueryOperator
from airflow.sdk import DAG

with DAG(
    dag_id="emqx_postgres_telemetry",
    start_date=pendulum.datetime(2024, 1, 1, tz="UTC"),
    schedule=None,
    catchup=False,
):
    SQLExecuteQueryOperator(
        task_id="summarize_telemetry",
        conn_id="emqx_telemetry_postgres",
        sql="""
            SELECT COUNT(*) AS reading_count,
                   AVG(temperature) AS avg_temperature,
                   MAX(temperature) AS max_temperature
            FROM mqtt_messages
            WHERE event_id = %(event_id)s AND temperature IS NOT NULL
        """,
        parameters={"event_id": "pg-001"},
        show_return_value_in_logs=True,
        do_xcom_push=True,
    )
```

手动触发 DAG。如果您只发布了一条温度值为 `21.5` 的 `pg-001` 消息，任务日志应显示读数条数为 1，平均温度和最高温度均为 `21.5`。

执行定时聚合时，请为每次 DAG 运行指定明确的查询时间范围。如果任务需要保存汇总记录，请采用幂等写入。使用 [ClickHouse](../data-integration/data-bridge-clickhouse.md) 或 [TimescaleDB](../data-integration/data-bridge-timescale.md) 时，请调整查询，并使用相应 Airflow Operator 或 Hook 支持的连接实现。

## 其他集成方式

- **Kafka**。使用 [Apache Kafka Sink](../data-integration/data-bridge-kafka.md) 写入 Kafka，每次 DAG 运行只消费一批范围明确的消息。配置好消费位点管理，确保任务重试时可以继续读取或重放预期的记录。
- **运维报表**。定时调用 [EMQX REST API](../../guides/api.md) 获取服务端统计数据或客户端信息。配置 Airflow HTTP 连接，并使用具备所需权限的 EMQX API 密钥。
