# Smart Data Hub

The Smart Data Hub section on the Dashboard allows you to create and configure the schema, schema validation rules, and message transformation rules.

- [**Schema Registry**](../../develop/integrations/data-quality/schema-registry.md): You can create an internal or external schema to be used in the schema validation or SQL rules. For how to create a schema on Dashboard, see [Schema Registry Example - Avro](../../develop/integrations/data-quality/avro.md) or [Schema Registry Example - Protobuf](../../develop/integrations/data-quality/protobuf.md).
- **Schema Validation**: Use a validation rule to ensure that data to be published to specific topics must conform to predefined data formats. For how to create validation rules, see [Configure Schema Validation in Dashboard](../../develop/integrations/data-quality/validate.md#apply-the-validator-to-the-sample-topic).
- **Message Transform**: Define transformation expressions to adapt data as it flows through the system. For how to create transformations, see [Configure Message Transformation in Dashboard](../../develop/integrations/data-quality/transform.md#configure-a-json-transformation).
