# Namespace

Starting from EMQX 5.9.0, the Namespace feature allows users to logically group MQTT clients and apply traffic limits within a single EMQX cluster. This feature enables scalable deployments where multiple client groups (such as business units, applications, or customers) share the same infrastructure while remaining logically separated.

The Namespace feature in EMQX consists of two parts:

- An **MQTT client namespace** groups MQTT clients by username, SNI, or other connection metadata. Each namespace can have its own quotas, rate limits, and settings for client ID and topic isolation.
- An **admin user namespace**, available since EMQX 6.0, uses [namespaced roles](../dashboard/system.md#namespaced-roles) to scope Dashboard, CLI, and API users to a specific namespace for managing namespace-aware resources. Cluster-wide metadata, such as MQTT subscription information, can remain visible across namespaces.

::: warning Trusted Deployments Only

The **admin user namespace** is intended for trusted internal deployments, such as separating teams or business units within one organization, to reduce the risk of accidentally changing each other's configurations. It does **not** provide strong isolation guarantees and is **not** a security boundary for public or untrusted multi-tenant deployments. If you are considering admin user namespaces for a public multi-tenant deployment, please contact EMQ sales: this use case is not currently supported out of the box.

For the **MQTT client namespace**, isolation between clients across namespaces is opt-in and must be explicitly configured. When clients across namespaces are not mutually trusted, see [Isolation Mechanisms](#isolation-mechanisms) for the required client ID overrides and topic mount points.

:::

Beginning with EMQX 6.1, namespace-related capabilities have been enhanced without changing their original semantics. These enhancements simplify multi-tenant isolation configuration and unify the behavior of topic isolation.

## What Is a Namespace

A Namespace in EMQX Enterprise is a mechanism used for logical isolation and resource management of MQTT clients. It allows users to divide clients from different businesses or tenants into separate namespaces within a shared EMQX cluster, achieving isolation in connections, messages, quotas, and more.

A namespace is identified by a special client attribute named `tns` (tenant namespace). This attribute is not created automatically; instead, it must be derived from client connection metadata, such as the username or Server Name Indication (SNI), through configuration.

A namespace becomes effective once it is created, regardless of whether it is created explicitly via the Dashboard or REST API, or automatically during client connection based on a defined rule.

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
  - Namespace administrators can create, edit, and delete rules in their own namespace. Starting with EMQX 6.3.4, the only part of the `rule_engine` configuration they can modify is `rules`. All other rule engine settings apply cluster-wide.
  - Cluster-wide metadata, such as MQTT subscription information, can be viewed across namespaces, subject to the user's role, scopes, and endpoint restrictions.
  - Cluster-level configurations not yet namespace-aware are visible but read-only for namespaced users, and only modifiable by global administrators.
  - Starting from EMQX 6.0.4, namespaced administrators can [manage API keys within their own namespace](../api.md#manage-api-keys-as-a-namespaced-administrator). Global keys and keys in other namespaces remain inaccessible.
- **Multi-Tenant Management**

  System administrators can manage multiple namespaces within the same cluster and delegate management of namespace-aware resources to each namespace's users.

## Operational Security for Admin Namespaces

Delegated namespace administrators can configure outbound targets for connectors, bridges, and actions. Without access controls, EMQX could send unintended requests to internal or sensitive destinations.

EMQX's server-side request forgery (SSRF) policy applies across namespaces. When enabled, it checks connector targets during configuration testing, creation, and updates. Starting with EMQX 6.3.0, these checks apply only to HTTP and MQTT connectors and do not cover runtime connections.

Starting with EMQX 6.3.4, global administrators can view the SSRF policy settings (`rule_engine.ssrf`) in the Dashboard or through the REST API, but cannot modify them through either interface. Namespace-scoped settings omit the policy. To enable it, set `rule_engine.ssrf.enable = true` in each node's `etc/emqx.conf` and run `emqx ctl conf reload` on that node.

To enforce an outbound network boundary for all connector types, add egress controls on the EMQX hosts:

- Allow outbound access only to approved destinations, such as identity providers (IdPs), webhooks, or connector backends.
- Deny access to instance metadata services, loopback addresses, link-local addresses, and internal management networks unless explicitly required. Typical metadata endpoints to block include `100.100.100.200`, `169.254.169.253`, `169.254.169.254`, and `fd00:ec2::254`.
- Review firewall rules whenever you add new integrations or management features that initiate outbound HTTP or TCP connections.

For details, see [Mitigate SSRF with Rule Engine Policy and Firewall Rules](../cluster/security.md#mitigate-ssrf-with-rule-engine-policy-and-firewall-rules).

## Isolation Mechanisms

EMQX is highly flexible and supports multiple isolation mechanisms even before namespaces were introduced.

Namespaces provide a unified tenant identifier (`client_attrs.tns`) that allows Client IDs, topic mountpoints, and related configurations to be organized around a consistent tenant context.

However, isolation policies still need to be explicitly configured based on business requirements. EMQX does not automatically enable Client ID or topic isolation when namespaces are enabled.

### Client ID Override

::: warning Required for Untrusted Multi-Tenant Deployments

If clients from different namespaces are not mutually trusted (for example, when each namespace represents an external customer or a separate organization), you **must** configure a Client ID override mechanism appropriate for when EMQX determines the namespace.

Without an override, a client in one namespace can reuse another tenant's Client ID. This can disconnect that tenant's client, hijack its persistent session, or cause a denial-of-service for that tenant. Authentication alone does not prevent these attacks because EMQX identifies sessions globally by the effective Client ID.

Pair this with [topic isolation using mountpoints](#topic-isolation-using-mountpoints) so that topic-level access cannot cross namespace boundaries either.

:::

If EMQX can determine the namespace before authentication from connection information such as the username, Client ID, or client certificate, configure `mqtt.clientid_override`. For example:

```hocon
mqtt.clientid_override = "concat([client_attrs.tns, '-', clientid])"
```

This rule prefixes the Client ID with the namespace to avoid conflicts. If the authentication backend determines the namespace or another value required for the replacement Client ID, configure the backend to return `clientid_override` instead. Do not configure both mechanisms. For details, see [Client ID Isolation](./namespace-global-settings.md#client-id-isolation).

### Topic Isolation Using Mountpoints

If clients in different namespaces need to publish or subscribe to the same topic names without interfering with each other, a mountpoint can be used to automatically prefix topics with the namespace.

In EMQX 6.0 and earlier, mountpoints were typically configured at the listener level, for example:

```hocon
listener.{TYPE}.{NAME}.mountpoint = "${client_attrs.tns}/"
```

In environments with multiple listeners, this required repetitive configuration.

Starting from EMQX 6.1, namespaces can be used as a unified topic mountpoint. Once a namespace is successfully identified, EMQX internally applies `{namespace}/` as the topic prefix, achieving the same isolation effect as listener mountpoints without requiring per-listener configuration.

To maintain backward compatibility, authorization (ACL) checks do not include the mountpoint prefix by default.

From EMQX 6.1 onward, you can enable this behavior by setting:

```hocon
authorization.include_mountpoint = true
```

This allows authorization backends to receive topics with the mountpoint prefix.

When `mqtt.namespace_as_mountpoint` is enabled, EMQX generates the `{namespace}/` prefix at connection time if the listener has no `mountpoint` configured and EMQX can identify the client's namespace. Starting in EMQX 6.3.4, EMQX also validates the prefix. If the prefix is not a valid MQTT topic name, for example, because it contains `+` or `#`, EMQX refuses the connection. The `/` topic level separator is still allowed.

::: warning Topic Isolation in Earlier 6.3 Releases

In earlier 6.3 releases, EMQX used the namespace as a prefix without this check. If the namespace was derived from a client-supplied value such as the username or client ID, a wildcard in the prefix could cause subscriptions to match topics in other namespaces.

To control which namespace values clients can use, either set `multi_tenancy.allow_only_managed_namespaces = true` or use authentication to enforce a strict format for the value used to derive the namespace. With `multi_tenancy.allow_only_managed_namespaces` enabled, EMQX accepts only clients whose namespace an administrator has created. For setup steps, see [Explicit Namespace Creation](./create-namespace.md#explicitly-create-a-namespace).

:::

### Rule Namespace Isolation

When `rule_engine.limit_selects_in_namespace` is enabled (the default), this setting prevents messages and client-related events from another namespace from triggering a namespaced rule. EMQX identifies the client namespace by the `client_attrs.tns` client attribute. Starting from EMQX 6.3.0, the setting also confines the output topic of the rule's Republish action to the rule's namespace.

After rendering the topic template, EMQX prepends `<namespace>/` if the rendered topic does not already start with `<namespace>/`. A topic that already starts with `<namespace>/` remains unchanged. Global rules and deployments with `rule_engine.limit_selects_in_namespace = false` continue to publish to the rendered topic without adding the rule namespace.

This Republish behavior does not depend on `mqtt.namespace_as_mountpoint`. The setting does not restrict clients from publishing or subscribing across namespaces. To isolate client topic access, configure topic isolation using mount points and authorization rules.

## Multi-Tenancy Capability Support

Namespaces are the core building block of EMQX multi-tenancy. Introduced in EMQX 5.9, namespace support has gradually expanded across multiple subsystems. EMQX supports the following multi-tenancy capabilities:

- **Unified management and MQTT namespaces** (6.0)

  The management plane (Dashboard, CLI, APIs) and the MQTT data plane share the same namespace model.

- **Rule and data integration isolation** (6.0)

  Namespace isolation is available for rules, actions, sources, and connectors.

- **Isolation for built-in database authentication** (6.1)

  Authentication data stored in the built-in database can be isolated by namespace.

- **Isolation for built-in database authorization** (6.1)

  Authorization rules can be scoped to specific namespaces.

- **Prometheus metrics isolation** (6.1; extended in 6.3)

  Starting from EMQX 6.1, metrics can be exposed and aggregated by namespace. Starting from EMQX 6.3, namespace isolation also applies to data integration metrics for rules, actions, and connectors. For scraping and filtering behavior, see [Scrape Data Integration Metrics by Namespace](../observability/prometheus.md#scrape-data-integration-metrics-by-namespace).

- **Topic Metrics collection isolation** (6.3)

  A Topic Metrics collection created by a namespaced administrator counts only messages published by clients in the same namespace. Namespaced administrators can manage only collections owned by their namespace, while global administrators can list collections across all namespaces. For more information, see [Topic Metrics](../observability/topic-metrics.md#namespace-isolation).

- **Retained message quota isolation**

  Resource usage related to retained messages can be limited per namespace.

## What's Next

Now that you understand what namespaces are and what they can achieve, here are the next steps to start using them in EMQX:

- **[Create Namespaces](./create-namespace.md)**: Learn how to create namespaces explicitly via the Dashboard or REST API, or automatically based on client metadata.
- **[Configure and Manage Namespaces](./configure-manage-namespace.md)**: Set rate limits and session quotas using either the Dashboard or REST API.
- **[Namespace Global Settings](./namespace-global-settings.md)**: Configure cluster-wide namespace behaviors, including namespace resolution, isolation mechanisms, topic mount points, and authorization handling.
- **[Quick Start: Experience Namespaces](./namespace-quick-start.md)**: Follow a hands-on guide using MQTTX to try out namespace-based client and topic isolation quickly.
