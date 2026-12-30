# Use Apache Airflow with EMQX

Use Apache Airflow to run batch jobs on MQTT data that EMQX writes to object storage or a database. In both examples, an EMQX rule and Sink store incoming messages, then an Airflow DAG reads the stored data.

## Before You Begin

- Prepare an EMQX deployment with data integration enabled and an Airflow 3 environment.
- Make sure EMQX can reach the storage destination and that Airflow workers can access it. Use separate credentials for the EMQX writer and the Airflow reader.
- Install providers and dependencies compatible with your Airflow version in every Airflow component that parses or runs the DAG. For the S3 example, install `apache-airflow-providers-amazon`, `pandas`, and `pyarrow`. For PostgreSQL, install `apache-airflow-providers-postgres`, which depends on the Common SQL provider.

## Read MQTT Data from Amazon S3

Use this path for file-based batch processing and analytics.

1. Follow [Send MQTT Data to Amazon S3](../data-integration/s3.md) to configure an S3 Sink. Use **Aggregated Upload** with Parquet and match the Avro schema to the fields selected by the rule. Publish a sample and wait for EMQX to upload the object.
2. Create an **Amazon Web Services** connection with ID `emqx_telemetry_s3` and grant `s3:GetObject` on the test object. If the DAG might start before the upload completes, also grant `s3:ListBucket` on the target bucket. Without it, Amazon S3 returns `403` for a missing object, which can cause the sensor to fail. For S3-compatible storage, configure the endpoint and credentials in the same Airflow connection.
3. Save the following DAG in your Airflow DAGs folder. Set `BUCKET` and `OBJECT_KEY` to the bucket and full object key of the uploaded file. The key excludes the bucket name and the `s3://` prefix. EMQX aggregated uploads can generate multiple files with distinct keys.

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

Trigger the DAG manually. Confirm that the sensor succeeds and the `inspect_parquet` task log shows the expected row count and object key. Use a small test object because this example reads the full file into memory. For scheduled batches, discover all objects for the interval and track the keys already processed. For JSON Lines, use the corresponding JSON Lines reader.

## Query MQTT Data in PostgreSQL

Use this path when EMQX already writes telemetry to a database and Airflow needs to run SQL analytics on it.

1. Follow [Send MQTT Data to PostgreSQL](../data-integration/data-bridge-pgsql.md) to create `mqtt_messages` and write the test event `pg-001`.
2. Create a **Postgres** connection with ID `emqx_telemetry_postgres`. Set the host, port, and database Airflow can reach, and give the account `SELECT` permission on `mqtt_messages`.
3. Save the following DAG in your Airflow DAGs folder. Change the event ID if you used a different test event.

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

Trigger the DAG manually. If you published `pg-001` once with a temperature of `21.5`, the task log should show a count of one and average and maximum temperatures of `21.5`.

For scheduled aggregation, query an explicit time window for each DAG run and use an idempotent write if the task stores summary rows. If you use [ClickHouse](../data-integration/data-bridge-clickhouse.md) or [TimescaleDB](../data-integration/data-bridge-timescale.md), adapt the query and use a connection implementation supported by the corresponding Airflow operator or hook.

## Other Integration Options

- **Kafka.** Use the [Apache Kafka Sink](../data-integration/data-bridge-kafka.md) and consume a bounded batch per DAG run. Configure offset management so retries can resume or replay the intended records.
- **Operational reporting.** Run scheduled requests to the [EMQX REST API](../../guides/api.md) for broker statistics or client information. Use an Airflow HTTP connection and an EMQX API key with the required permissions.
