# Use ACL File

EMQX supports authorization checks against the predefined rules stored in ACL files. You can configure multiple authorization check rules in the file. After receiving the client's operation request, EMQX matches the authorization rules in order from top to bottom. After successfully matching a rule, EMQX allows or denies the current request according to the setting, and stops matching subsequent rules. 

File-based ACL is simple and lightweight. It is suitable to configure generic rules. For hundreds or more per-client rules, it is recommended to use other authorization sources, and a file-based ACL can serve as a safety guard at the end of the authorization chain. 

::: tip Prerequisite
Starting from 5.0, file-based ACL rules can be edited and reloaded from the EMQX Dashboard UI.

Be familiar with the basic concepts of [Authorization](./authz.md).

:::

## ACL File Format

Before the authorization check based on the ACL file, you need to store the authorization rules in the file in the form of [Erlang tuples](https://www.erlang.org/doc/reference_manual/data_types.html#tuple) data list.

The ACL configuration file is a list of Erlang tuples ending with a period. A _tuple_ is a comma-separated list of expressions. The whole list is enclosed in curly braces.

The `%%` prefix identifies comment strings and will be abandoned in the parsing process.

EMQX 7.0 ships the following rules in `etc/acl.conf`. They apply to new installations and to deployments using the shipped file unchanged. If you maintain a custom ACL, compare your active rules with these defaults when upgrading.

```erlang
%% {allow, {username, "dashboard"}, subscribe, ["$SYS/#"]}.
%% {allow, {ipaddr, "127.0.0.1"}, all, ["$SYS/#", "#"]}.

{deny, all, subscribe, ["$SYS/#", {eq, "#"}, {eq, "+/#"}]}.
{deny, all, all, ["$LINK/#"]}.
{allow, {security_profile, legacy}}.
```

The `dashboard` MQTT username has no special subscription permission. To restore its previous access to `$SYS/#`, uncomment its rule above the subscription deny, or add an equivalent allow rule in an authorization source checked earlier.

The `$LINK/#` rule denies both publishing and subscribing under either security profile. On a cluster that accepts a link, allow the authenticated peer before this deny. See [Configure MQTT Connections](../../../develop/cluster-linking/configuration.md#configure-mqtt-connections). The final allow applies only under the `legacy` profile. For a deny-by-default production ACL, end the file with `{deny, all}.` and set `authorization.no_match = deny`.

The rules are matched from top to bottom. If a rule matches, its permission is applied, and the remaining rules are ignored.

- The first position in a tuple indicates the permission applied if the rule is successfully hit. The possible values are:
  * `allow`
  * `deny`

- The second position of a tuple describes clients for whom the rule takes effect. The following terms and their combinations can be used to specify the clients:
  * `{username, "dashboard"}`: clients with user name `dashboard`; also can be `{user, "dashboard"}`
  * `{username, {re, "^dash"}}` : clients with user name matching the [regular expression](https://www.erlang.org/doc/apps/stdlib/re#module-perl-like-regular-expression-syntax) `^dash`
  * `{clientid, "dashboard"}` : clients with client ID `dashboard`; also can be `{client, "dashboard"}`
  * `{clientid, {re, "^dash"}}` : clients with client ID matching the [regular expression](https://www.erlang.org/doc/apps/stdlib/re#module-perl-like-regular-expression-syntax) `^dash`
  * `{client_attr, "name", "dashboard"}` : clients with client attribute `name` equal to `dashboard`
  * `{client_attr, "name", {re, "^dash"}}` : clients with client attribute `name` matching the [regular expression](https://www.erlang.org/doc/apps/stdlib/re#module-perl-like-regular-expression-syntax) `^dash`
  * `{ipaddr, "127.0.0.1"}`: clients connecting from IP address `127.0.0.1`. Netmasks are allowed. If EMQX is behind a load balance, `proxy_protocol` should be enabled for the client's MQTT listener. 
  * `{ipaddrs, ["127.0.0.1", ..., ]}` : clients connecting from one of the specified IP addresses `127.0.0.1, ..., `. Netmasks are allowed.
  * `all` : any clients
  * `{'and', [Spec1, Spec2, ...]}` : clients satisfying _all_ of the specifications from the list
  * `{'or', [Spec1, Spec2, ...]}` : clients satisfying _any_ of the specifications from the list

- The third position of the tuple indicates the operation to which the rule is applicable
  * `publish` : the rule applying to publish operations
  * `subscribe` : the rule applying to subscribe operations
  * `all` : the rule applying to both publish and subscribe operations
  * EMQX v5.1.1 and later support checking QoS and retained message flags in publish and subscribe operations. You can specify the QoS or retained message flag by adding `qos` or `retain` to the third position, for example:
    * `{publish, [{qos, 1}, {retain, false}]}`: deny publishing retained message with a QoS of 1
    * `{publish, {retain, true}}`: deny publishing retained messages
    * `{subscribe, {qos, 2}}`: deny subscribing to topics with QoS2

- The fourth position of the tuple specifies the topics to which the rule applies. The topics are specified with a list op _patterns_. [Topic placeholders](./authz.md#topic-placeholders) can be used. The following patterns are available:
  * A string value, like `"t/${clientid}"`: It uses topic placeholders. When a client with ID as `emqx_c` triggers the authorization check, it matches the topic `t/emqx_c`  precisely. 
  * A string value, like `"$SYS/#"`: It is a standard topic filter allowing wildcards. Topic filters match topics according to the [MQTT specification rules](http://docs.oasis-open.org/mqtt/mqtt/v3.1.1/errata01/os/mqtt-v3.1.1-errata01-os-complete.html#_Toc442180920). For example, `$SYS/#` matches topics `$SYS/foo`, `$SYS/foo/bar` for publish and topics `$SYS/foo`, `$SYS/foo/#`, and `$SYS/#` for subscribe. Topic [placeholders](./authz.md#topic-placeholders) are also available.
  * An `eq` tuple, like `{eq, "foo/#"}`: It indicates full equivalence of topic characters. This pattern matches exactly `foo/#` topic for all operations. Wildcards or placeholders are not taken into account, i.e., topic `foo/bar` is not matched.

Additionally, there are two special rules. These rules are usually used as default at the end of the configuration.
- `{allow, all}` : allow all operations.
- `{deny, all}` : deny all operations.

## Configure with Dashboard

EMQX configures a file-based authorizer by default. You can click **Settings** in the **Actions** column to view or edit its configuration. To create another file-based authorizer, click **Create**, select **File** as the **Backend**, and click **Next**. The **Configuration** step is shown below.

<img src="./assets/dashboard-edit-ACL-file_ee.png" alt="dashboard-edit-ACL-file_ee" style="zoom:67%;" />

In the **Configuration** step:

- **Precondition**: Enter an optional Variform expression. EMQX invokes this authorizer only when the expression evaluates to `true`. For details, see [Authorizer Preconditions](./authz.md#authorizer-preconditions).
- **ACL File**: Enter the authorization rules. For more information about the file format and fields, see [ACL File Format](#acl-file-format).

## Configure with Configuration File

The file-based authorizer is identified by type `file`.

Sample configuration:

```bash
authorization {
  deny_action = ignore
  no_match = deny
  sources = [
    {
      type = file
      enable = true
      path = "etc/acl.conf"
    }
  ]
}
```

Where,

- `type`: Data source types of authorizer; here is `file`.
- `enable`: Whether to activate the authorizer; optional value: `true`, `false`.
- `precondition`: Optional Variform expression. EMQX invokes this authorizer only when the expression evaluates to `true`. If `precondition` is omitted or empty, no precondition is applied. For details, see [Authorizer Preconditions](./authz.md#authorizer-preconditions).
- `path`: Configuration file path; default value: `etc/acl.conf`. If file-based authorizer is edited through Dashboard or REST API, EMQX stores the new file to `data/authz/acl.conf` and stops reading the configuration in the original file.

<!--For detailed parameter list, see [authz-file](../../configuration/configuration-manual.html#authz-file). Need to update the link later-->

::: tip

The initial file provided by the `path` config is not mutable to EMQX.
If rules are updated from the dashboard UI or management API, the new rules
will be stored in `data/authz/acl.conf`, and this original config will no longer be loaded.

::: <!--This note is not in the Chinese file anymore, remove?-->
