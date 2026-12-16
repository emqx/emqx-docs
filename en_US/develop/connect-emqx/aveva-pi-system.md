# Connect PI Connector for MQTT to EMQX

Use EMQX as the broker for an existing AVEVA PI Connector for MQTT deployment. The PI Connector subscribes as an MQTT client and ingests supported Sparkplug messages into PI System.

For devices that publish plain JSON, use [an HTTP Server Sink to send OMF data to PI Web API](../integrations/aveva-pi-system/send.md). For AVEVA Adapter for MQTT deployments, use the payload format and data selection settings documented for the installed adapter.

## Before You Begin

- Prepare a running PI Connector for MQTT with its PI System destination configured. Consult the documentation for your installed version for supported Sparkplug messages and data source settings.
- Prepare a Sparkplug publisher with a known metric and verify that the PI Connector host can reach the EMQX MQTT listener.

## Configure EMQX

1. In the Dashboard, go to **Management** -> **Listeners**. Verify the listener address and port. For production, use an [MQTT over TLS listener](../tls/enable.md) and configure the PI Connector to trust the broker certificate.
2. In **Access Control** -> **Authentication**, create a dedicated user such as `pi-connector` in your password authentication backend.
3. In **Access Control** -> **Authorization**, allow this identity to subscribe to the required Sparkplug topic filters. For a test group named `FactoryA`, use `spBv1.0/FactoryA/#`. Restrict other access to the operations required by your deployment.

## Configure the PI Connector

In PI Data Collection Manager, configure the PI Connector's MQTT data source with the EMQX host, listener port, and dedicated user credentials. Follow the [AVEVA data source configuration guide](https://docs.aveva.com/bundle/pi-connector-administration/page/1011362.html) and the instructions for your installed connector version to select the Sparkplug data to collect. Use `spBv1.0/FactoryA/#` in the EMQX authorization rule to grant subscription access for the test group. If your connector version exposes a Client ID setting, use a unique value such as `pi-connector-01`. For TLS, configure trust for the CA that signed the EMQX server certificate.

## Verify Data Collection

1. Start the PI Connector. In the EMQX Dashboard, go to **Monitoring** -> **Clients** and confirm that the PI Connector is connected with the expected identity.
2. Start or restart the test Sparkplug publisher so it sends the applicable birth messages, then publish a changed reading on the configured data topic.
3. In PI System Explorer, PI Vision, or PI DataLink, locate the PI point using the configured point prefix, connector name, data source name, Sparkplug namespace, group ID, node ID, device ID for device metrics, and metric name. Confirm the expected value and timestamp. If data is missing, check the client's subscription, the publisher's group and identity, and the PI Connector's data source and destination configuration. See [AVEVA's PI point naming rules](https://docs.aveva.com/bundle/pi-connector-for-mqtt-sparkplug/page/1010371.html).

See [Sparkplug B](../integrations/data-quality/sparkplug.md) for how EMQX handles Sparkplug messages. See [AVEVA's PI Connector for MQTT format guidance](https://pisystem.feedback.aveva.com/ideas/PICNCTRS-I-158) for the distinction between PI Connector and Adapter input support.
