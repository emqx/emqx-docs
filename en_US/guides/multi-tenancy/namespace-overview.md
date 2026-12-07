# Namespace

Starting from EMQX 5.9.0, the Namespace feature allows users to logically group MQTT clients and apply traffic limits within a single EMQX cluster. This feature enables scalable deployments where multiple client groups (such as business units, applications, or customers) share the same infrastructure while remaining logically separated.

The Namespace feature in EMQX consists of two parts:

- An **MQTT client namespace** groups MQTT clients by username, SNI, or other connection metadata. Each namespace can have its own quotas, rate limits, and settings for client ID and topic isolation.
- An **admin user namespace**, available since EMQX 6.0, uses [namespaced roles](../dashboard/system.md#namespaced-roles) to scope Dashboard, CLI, and API users to a specific namespace for managing namespace-aware resources. Cluster-wide metadata, such as MQTT subscription information, can remain visible across namespaces.

::: warning Trusted Deployments Only

The **admin user namespace** is intended for trusted internal deployments, such as separating teams or business units within one organization, to reduce the risk of accidentally changing each other's configurations. It does **not** provide strong isolation guarantees and is **not** a security boundary for public or untrusted multi-tenant deployments. If you are considering admin user namespaces for a public multi-tenant deployment, please contact EMQ sales: this use case is not currently supported out of the box.

For the **MQTT client namespace**, isolation between clients across namespaces is opt-in and must be explicitly configured. When clients across namespaces are not mutually trusted, see [Isolation Mechanisms](#isolation-mechanisms) for the required client ID overrides and topic mount points.

:::

## What Is a Namespace

A Namespace in EMQX Enterprise is a mechanism used for logical isolation and resource management of MQTT clients. It allows users to divide clients from different businesses or tenants into separate namespaces within a shared EMQX cluster, achieving isolation in connections, messages, quotas, and more.

Namespaces are identified by a special client attribute `tns` (tenant namespace), which can be extracted from the client's connection metadata, such as the username or Server Name Indication (SNI).

> **Typical use cases include**: multiple business units sharing a cluster within an enterprise, tenant-level resource isolation management, centralized access control, etc.

### What Namespaces Can Achieve

- **Logical Isolation of Clients and Messages**

  Namespaces enable you to logically separate clients across different tenants by isolating client IDs and topic spaces.

  ::: tip Note

  Enabling namespaces does not automatically apply client ID overrides or topic prefixes. These features must be manually configured. See [Isolation Mechanisms](#isolation-mechanisms) for details.

  :::

- **Tenant-Level Quotas and Connection Control**

  You can define limits on the number of concurrent connections and message publish rates for each namespace, helping to ensure fair usage and system stability.

- **Enhanced Logging and Operational Visibility**

  Logs automatically include the namespace identifier (`tns`), making it easier to trace client activity, detect issues, and perform tenant-level diagnostics.

- **Namespace-Based Resource Monitoring**

  Namespaces provide a clean boundary for collecting metrics such as connection count and message throughput per tenant, essential for capacity planning and operational insight.

- **Admin User Isolation**

  Starting from EMQX 6.0, namespaces are extended to Dashboard, CLI, and API users through [namespaced roles](../dashboard/system.md#namespaced-roles). See the [Trusted Deployments Only](#namespace) notice at the top of this page for the trust model and required safeguards.

  - Admin users can be created with roles restricted to a specific namespace, e.g., `ns:team_a::administrator`.
  - Namespaced users can view and manage namespace-aware resources, such as rules, connectors, actions, and sources, only within their assigned namespace and according to their role and scopes.
  - Starting with EMQX 6.0.6, namespace administrators can create, edit, and delete rules under `rule_engine.rules` in their own namespace. All other `rule_engine` settings are cluster-wide.
  - Cluster-wide metadata, such as MQTT subscription information, can be viewed across namespaces, subject to the user's role, scopes, and endpoint restrictions.
  - Cluster-level configurations not yet namespace-aware are visible but read-only for namespaced users, and only modifiable by global administrators.
  - Starting from EMQX 6.0.4, namespaced administrators can [manage API keys within their own namespace](../api.md#manage-api-keys-as-a-namespaced-administrator). Global keys and keys in other namespaces remain inaccessible.

- **Multi-Tenant Management**

  System administrators can manage multiple namespaces within the same cluster and delegate management of namespace-aware resources to each namespace's users.

## Operational Security for Admin Namespaces

Delegated namespace administrators can configure outbound targets for connectors, bridges, and actions. Without access controls, EMQX could send unintended requests to internal or sensitive destinations.

EMQX's server-side request forgery (SSRF) policy applies across namespaces. When enabled, it checks connector targets during configuration testing, creation, and updates. Starting with EMQX 6.0.4, these checks apply only to HTTP and MQTT connectors and do not cover runtime connections.

Starting with EMQX 6.0.6, global administrators can view the SSRF policy settings (`rule_engine.ssrf`) in the Dashboard or through the REST API, but cannot modify them through either interface. Namespace-scoped settings omit the policy. To enable it, set `rule_engine.ssrf.enable = true` in each node's `etc/emqx.conf` and run `emqx ctl conf reload` on that node.

To enforce an outbound network boundary for all connector types, add egress controls on the EMQX hosts:

- Allow outbound access only to approved destinations, such as identity providers (IdPs), webhooks, or connector backends.
- Deny access to instance metadata services, loopback addresses, link-local addresses, and internal management networks unless explicitly required. Typical metadata endpoints to block include `100.100.100.200`, `169.254.169.253`, `169.254.169.254`, and `fd00:ec2::254`.
- Review firewall rules whenever you add new integrations or management features that initiate outbound HTTP or TCP connections.

For details, see [Mitigate SSRF with Rule Engine Policy and Firewall Rules](../cluster/security.md#mitigate-ssrf-with-rule-engine-policy-and-firewall-rules).

## Isolation Mechanisms

EMQX offers high flexibility and has supported various isolation methods even before the namespace feature. The namespace feature provides a unified tenant identifier field (`client_attrs.tns`), allowing configurations like client ID and topic mount points to be organized and managed around unified tenant information.

Client ID and topic isolation are not enabled automatically. Configure them manually based on your trust model and business requirements. Starting from EMQX 6.0.3, rule trigger isolation is enabled by default, but it only limits which messages and events can trigger namespaced rules. It does not replace client ID or topic isolation.

- **Client ID Override**

  ::: warning Required for Untrusted Multi-Tenant Deployments

  If clients from different namespaces are not mutually trusted (for example, when each namespace represents an external customer or a separate organization), you **must** configure `mqtt.clientid_override`. Without it, a client in one namespace can reuse another tenant's client ID, kicking it offline, hijacking its persistent session, or causing a denial-of-service for that tenant. Authentication does not prevent this: session takeover happens at the connection layer before ACLs apply.

  Pair this with [topic isolation using mount points](#isolation-mechanisms) so that topic-level access cannot cross namespace boundaries either.

  :::

  If you want clients in different namespaces to use the same client ID to connect to EMQX, you can set a client ID override rule. For example:

  ```hocon
  mqtt.clientid_override = "concat([client_attrs.tns, '-', clientid])"
  ```

  This rule adds the namespace as a prefix to the client ID to avoid conflicts.

- **Topic Isolation Using Mount Points**

  If clients in different namespaces need to publish or subscribe to the same topic names without affecting each other, you can use mount points to automatically add namespace prefixes:

  ```
  listener.{TYPE}.{NAME}.mountpoint = "${client_attrs.tns}/"
  ```

  This setting adds a namespace prefix to the topic name.

  ::: warning Validate the Namespace Value

  EMQX inserts the namespace into the topic prefix without checking it. When the namespace comes from a value that the client supplies, such as the username or the client ID, a client can choose a namespace that contains the MQTT wildcard `+`. Its subscriptions then also match the topics of other namespaces.

  To prevent this, either set `multi_tenancy.allow_only_managed_namespaces = true` or use authentication to enforce a strict format for the value used to derive the namespace. With this setting enabled, EMQX accepts only clients whose namespace an administrator has created. For setup steps, see [Explicit Namespace Creation](./create-namespace.md#explicit-namespace-creation).

  :::

- **Rule Trigger Isolation**

  With `rule_engine.limit_selects_in_namespace` enabled, a rule that belongs to a namespace is triggered only by messages and client-related events from clients in that same namespace. EMQX identifies the client namespace by the `client_attrs.tns` client attribute.

  This setting only prevents rules from being triggered by messages or events from another namespace. It does not restrict clients from publishing or subscribing across namespaces. To isolate client topic access, configure topic isolation using mount points and authorization rules.

For details on the current state of namespace isolation and planned future work, see the [Multi-Tenancy Roadmap](#multi-tenancy-roadmap).

## Enable Namespaces

To enable the namespace feature, you must first tell EMQX how to determine which namespace a client belongs to. This is done by setting a special client attribute called `tns` (tenant namespace).

### Enable Namespaces via Configuration File

You can extract the `tns` attribute from the connection metadata, such as the client's username, SNI, or other fields.

For example, to use the client's username as the namespace identifier, you can apply the following configuration:

```
mqtt.client_attrs_init = [{expression = username, set_as_attr = tns}]
```

### Enable Namespaces via Dashboard

You can also enable namespaces using the EMQX Dashboard:

1. Navigate to **Management** -> **MQTT Settings** -> **General** tab, and locate the **Client Attributes** section.
2. Click **Add**, and fill in the following information:
   - **Attribute**: `tns`
   - **Attribute Expression**: For example, if you want to use the client's username as the namespace identifier, enter `username`. You may also use other variables. For more information on attribute expressions, refer to [Set Client Attributes](../../develop/client-attributes/client-attributes.md#set-client-attributes).
3. Click **Save Changes**.

## Multi-Tenancy Roadmap

The following features are being rolled out progressively:

- Unify management namespaces and MQTT namespaces.
- Implement isolation for built-in database authentication.
- Implement isolation for built-in database authorization.
- Implement quota isolation for retained messages.
- Implement isolation for Prometheus metrics.

::: tip Update

As of EMQX 6.0, isolation for Rules, Actions, Sources, and Connectors has been fully implemented and is no longer part of the roadmap.
:::

## What's Next

Now that you understand what namespaces are and what they can achieve, here are the next steps to start using them in EMQX:

- **[Create Namespaces](./create-namespace.md)**
  Learn how to create namespaces explicitly via the Dashboard or REST API, or automatically based on client metadata.
- **[Configure and Manage Namespaces](./configure-manage-namespace.md)**
  Set rate limits and session quotas using either the Dashboard or REST API.
- **[Quick Start: Experience Namespaces](./namespace-quick-start.md)**
  Follow a hands-on guide using MQTTX to quickly try out namespace-based client and topic isolation.
