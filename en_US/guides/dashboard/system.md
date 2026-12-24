# System

The **System** menu in the EMQX Dashboard provides access to system management options such as user and role management, audit logs, API keys, licensing, SSO, data backup and restore, hot upgrade, and general settings.

## Users

The **Users** page provides an overview of all active Dashboard users, including those generated via the [CLI](../cli.md).

To add new users, click the **+ Create** button in the page's top-right corner. A pop-up dialog will appear, prompting you to input the necessary user details. Once entered, click the **Create** button to generate the user account. You can easily access these options through the Actions column for further user management, such as editing users, updating passwords, or deleting users' information.

> Starting from EMQX 5.0.0, Dashboard usernames and passwords cannot be used directly as Basic authentication credentials for REST API requests. To use a Dashboard user's identity for REST API access, obtain a bearer token through the [Dashboard login flow](../api.md#bearer-token-authentication).

<img src="./assets/ee-users.png" alt="image" style="zoom:67%;" />

### Role-Based Access Control

Starting from EMQX 5.3, the Dashboard introduces the Role-Based Access Control (RBAC) feature for EMQX Enterprise users.

RBAC allows you to assign permissions to users based on their roles within the organization. This feature simplifies authorization management, enhances security by restricting access, and improves organizational compliance, making it an essential access control mechanism for the Dashboard.

Currently, either of the following two predefined roles can be set for a user. You can select the role from the **Role** dropdown when you create users.
+ **Administrator**

    Administrators have full access to manage all EMQX features and resources, including client management, system configuration, API key, and user management.

+ **Viewer**

    Viewers have read-only access to permitted EMQX data and configurations. They cannot create, modify, or delete data. Starting from EMQX 6.3.3, only global administrators can [export the plain-text HOCON configuration](../api.md#roles-and-permissions).

    Viewers can [view the backup file list](../backup-restore.md#manage-backup-files-in-dashboard). Starting from EMQX 6.3.3, only administrators can download backup files within the scope they administer.

### Login User Scopes

You can assign scopes to Dashboard login users to further restrict which parts of the API they can access within their role. Starting from EMQX 6.3.2, Dashboard users can use the [11 API-key scopes](../api.md#built-in-api-key-scopes) and 4 additional scopes that apply only to browser sessions:

| Scope | Required role | Purpose |
| --- | --- | --- |
| `user_management` | Administrator | Manage Dashboard users (create / update / delete). |
| `sso_management` | Administrator | Manage SSO backends and SSO user records. |
| `api_key_management` | Administrator | Manage API keys. |
| `mfa_management` | Global Administrator or Global Viewer | Manage own MFA; administrators can manage other users’ MFA. |

Three of these scopes (`user_management`, `sso_management`, and `api_key_management`) require the Administrator role and cannot be assigned to Viewers. For global users, the exception is `mfa_management`: Global Viewers can hold it, but it only allows them to manage MFA on their own account. It does not grant access to other users’ MFA settings. This is useful when you want global Viewer accounts to be able to re-enroll or recover their own authenticator without gaining any additional privileges. Starting from EMQX 6.3.2, namespaced users cannot be assigned `mfa_management`.

When you create a global user in the Dashboard, the **Namespace** option is off and **Permission Mode** is set to **Role Default Scopes** by default. Select one of the following modes:

- **Role Default Scopes**: Use the defaults for the selected role. Changes to the role defaults take effect automatically.
- **Privilege Scopes**: Select from `system`, `user_management`, `api_key_management`, and `sso_management`. These scopes provide administrator-equivalent capabilities.
- **Custom Restricted Permissions**: Select from the scopes available to the role that are outside the administrator-equivalent group, such as `connections`, `publish`, `data_integration`, `monitoring`, `plugin_api`, and `mfa_management`. If you leave the scope list empty, the user cannot access scope-protected APIs.

<img src="./assets/user_scopes.png" alt="Create a global Dashboard user and select a permission mode" style="zoom:67%;" />

Namespaced users use a separate scope-assignment flow, and the available scopes remain limited by their role and namespace. For configuration steps, see [Create a User with a Namespaced Role](#create-a-user-with-a-namespaced-role).

| User Type | Default Permissions |
| --- | --- |
| Global Administrator | All 15 scopes: the 11 API-key scopes and the 4 login-only scopes. |
| Global Viewer | The 11 API-key scopes. `mfa_management` is granted only when explicitly assigned. |
| Namespace Administrator | Connections, Monitoring, Data Integration, Access Control, System, Cluster, License, Plugin API, User Management, and API Key Management. |
| Namespace Viewer | Connections, Monitoring, Data Integration, Access Control, System, Cluster, License, and Plugin API. No login-only scopes are included. |

::: warning Administrator-Equivalent Scopes Must Stand Alone

The following administrator-equivalent scopes are grouped under **Privilege Scopes** in the Dashboard and referred to as `privilege scopes` in validation messages:

- `system` covers configuration management (`/configs*`, `/data/*`, ...). A user holding `system` can update any configuration subtree or restore backup archives that contain stored user and API key records.
- `user_management` lets the holder create or modify other Dashboard users, including ones with any scope set.
- `api_key_management` lets the holder create or modify API keys, including ones with any scope set.
- `sso_management` lets the holder rotate or reconfigure an SSO backend, which can change how administrators authenticate.

Each listed scope grants administrator-equivalent permissions. Combining one of these scopes with a scope outside this group would not reduce the user's effective permissions.

Starting from EMQX 6.0.4, an explicit scope list for a global Dashboard user cannot combine any of the administrator-equivalent scopes above with a scope outside this group. The create or update request returns HTTP 400, and no scope changes are applied. Assign either only administrator-equivalent scopes or only scopes outside this group, depending on the required permissions. `mfa_management` is outside the administrator-equivalent group.

Users with a mixed scope list created before EMQX 6.0.4 continue to work, and their administrator-equivalent scopes remain effective. When you edit such a global user in the Dashboard, the form displays a compatibility warning and requires you to select **Privilege Scopes**, **Custom Restricted Permissions**, or **Role Default Scopes** before saving. An explicit scope list must contain either only administrator-equivalent scopes or only scopes outside this group. Using the role defaults or granting no scopes does not trigger this restriction.

This mutual-exclusion rule does not apply to namespaced Dashboard users. These users can combine scopes allowed for their namespaced role. For namespace-aware resources, access remains limited to their assigned namespace.

:::

#### Role Changes and Scope Compatibility

When you change the selected role or namespace while configuring a user in the Dashboard, the form removes scopes that are not supported by that role or namespace and displays a warning. When you use the REST API, EMQX checks whether the user's scopes are compatible with the new role. An incompatible request is rejected with HTTP 400. To resolve the error, include a `scopes` list in the same request that is valid for the new role.

For example, if you demote a global Administrator to Viewer and that user holds `user_management`, `sso_management`, or `api_key_management`, the request will be rejected because those scopes require the Administrator role. Include a `scopes` list containing only Viewer-compatible scopes to complete the change. The `mfa_management` scope remains compatible with a global Viewer. Starting from EMQX 6.3.2, the REST API accepts only `connections`, `monitoring`, `data_integration`, `access_control`, `system`, `cluster_operations`, `license`, and `plugin_api` for a namespaced Viewer; a request containing any other scope returns HTTP 400.

### Default Administrator Protection

The `dashboard.default_username` account (created with the password configured in `dashboard.default_password`) is a break-glass account. To make sure the system can always be recovered when other administrators are misconfigured or have lost access, the default user is protected from accidental lockout:

- It **cannot be deleted** from the Dashboard or REST API. The Delete button is disabled.
- Its role **cannot be changed** away from `administrator`.
- Its scope set **cannot be customized**; it always uses the full administrator permissions.
- Its description and password **can** be edited normally.

Other administrators are unaffected and can be deleted as long as at least one administrator remains in the system.

### Self-Service Boundaries

Every Dashboard user is allowed to perform two self-service actions regardless of their scopes:

- Change their own password.
- Enroll or re-enroll their own TOTP / MFA. Disabling MFA is also allowed, unless an administrator has explicitly required MFA for the user’s account. In that case, the `mfa_management` scope is needed to disable it.

All other profile updates (description, role, scopes assigned by an administrator) require the appropriate scope on the acting user and are not bypassed, even when the target is the acting user.

### Namespaced Roles

Starting from EMQX 6.0, the Dashboard supports namespaced roles. This feature extends role-based access control by limiting management of namespace-aware resources to the user's assigned namespace.

::: warning Trusted Deployments Only

Namespaced admin access is intended for trusted internal deployments, such as separating teams or business units within one organization, to reduce the risk of accidental cross-team configuration changes. This feature does not provide strong isolation guarantees and is not suitable as a security boundary for public or untrusted multi-tenant deployments.

If you allow delegated administrators to manage namespace-scoped resources, enable the rule engine SSRF policy. Starting from EMQX 6.3.0, this policy validates HTTP and MQTT connector targets only when a connector configuration is tested, created, or updated. It does not cover other connector types or runtime connections. Add host-level egress controls such as `iptables` or `nftables` to enforce a complete outbound network boundary. See [Mitigate SSRF with Rule Engine Policy and Firewall Rules](../cluster/security.md#mitigate-ssrf-with-rule-engine-policy-and-firewall-rules).

:::

::: tip

To learn more about the namespaces, see [Namespace](../multi-tenancy/namespace-overview.md).

:::

#### Create a User with a Namespaced Role

When creating a new user in the Dashboard, the **Namespace** option is off by default. Enable it and select a namespace to create a user with a namespaced role.

::: tip Prerequisite

1. Create a managed namespace (for example, `namespace_01`) in the Dashboard. For instructions, see [Create Namespaces](../multi-tenancy/create-namespace.md).
2. Ensure your EMQX license and cluster are running EMQX 6.0 or later.

:::

1. Navigate to **System** -> **Users** and click **+ Create**.
2. Configure the user:
   - **Username**: Unique identifier for the user.
   - **Note**: Optional description.
   - **Password**: User’s login password.
   - **Role**: Select either **Administrator** or **Viewer**.
   - **Namespace**: Off by default. Turn it on and select an existing namespace (for example, `namespace_01`).
   - **Use Role Default Scopes**: After you turn on **Namespace**, this field replaces the three-option **Permission Mode** field and is enabled by default. Keep it enabled to use the defaults for the selected namespaced role, or turn it off to assign explicit scopes.
   - **Scopes**: Appears when **Use Role Default Scopes** is off. Select from the scopes that the selected role can hold in the namespace; leaving it empty grants no scopes.

   <img src="./assets/create-namespaced-user.png" alt="Create a namespaced user and assign explicit scopes" style="zoom:67%;" />

3. Click **Create** to finish.

When creating users via the CLI or API, the role must be explicitly specified in the following format:

```
ns:<NAMESPACE>::<ROLE>
```

For example:

- `ns:namespace_01::administrator`
- `ns:namespace_01::viewer`

Starting from EMQX 6.3.0, the namespace in a namespaced role must not be listed in `multi_tenancy.deny_namespaces`. EMQX rejects roles that use a denied name. For configuration details, see [Denied Namespace Names](../multi-tenancy/namespace-global-settings.md#denied-namespace-names).

#### Behavior of Namespaced Users

- **Scoped resources**: For namespace-aware resources, such as connectors, actions, sources, and rules, namespaced users can view and manage resources only within their assigned namespace, subject to their role and scopes.
- **Cluster-wide metadata**: Namespaced users can view metadata such as MQTT subscription information across namespaces, subject to their role, scopes, and endpoint restrictions.
- **Cluster-level settings**: Configurations not yet namespace-aware remain read-only for namespaced users. Only global administrators can modify them.
- **Blocked message-content endpoints**: Certain REST API endpoints that access or manipulate raw MQTT message content are unavailable to namespaced users and return `403 Forbidden`. These endpoints are accessible only to global administrators:
  - Mqueue messages: `GET /clients/:clientid/mqueue_messages`
  - Inflight messages: `GET /clients/:clientid/inflight_messages`
  - Retained messages: `GET /mqtt/retainer/messages`, `GET /mqtt/retainer/message/:topic`, `DELETE /mqtt/retainer/message/:topic`, `DELETE /mqtt/retainer/messages`
  - Delayed messages: `GET /mqtt/delayed/messages`, `GET /mqtt/delayed/messages/:node/:msgid`, `DELETE /mqtt/delayed/messages/:node/:msgid`, `DELETE /mqtt/delayed/messages/:topic`
- **Global-only File Transfer content endpoints**: The File Transfer store is global and is not namespace-aware. To prevent access to files uploaded by clients outside the caller's namespace, the following endpoints are unavailable to namespaced Dashboard users and API keys of any role:
  - List files: `GET /file_transfer/files`
  - List files for a transfer: `GET /file_transfer/files/:clientid/:fileid`
  - Download a file: `GET /file_transfer/file`

  Global Dashboard users and API keys retain access according to their roles and scopes. The `/file_transfer` configuration endpoint is not affected.
- **Trace scoping**: When accessing trace endpoints, namespaced users see only traces that belong to their namespace. Attempts to stop, download, stream logs, or delete a trace from a different namespace (`PUT /trace/:name/stop`, `GET /trace/:name/download`, `GET /trace/:name/log`, `GET /trace/:name/log_detail`, `DELETE /trace/:name`) return `404 Not Found`, so the existence of cross-namespace traces is not leaked. The bulk-delete endpoint (`DELETE /trace`) returns `403 Forbidden` for namespaced users; only global administrators can clear all traces.
- **Audit log access**: Starting from EMQX 6.3.2, namespaced users cannot view the cluster-wide audit log. Only global administrators and global viewers can view audit log entries. For details, see [Audit Log Access](./audit-log.md#audit-log-access).
- **API key management**: Namespaced administrators can create, list, read, update, and delete API keys within their own namespace. They cannot create global API keys or keys in another namespace. Keys outside their namespace are hidden. For detailed REST API behavior, see [Manage API Keys as a Namespaced Administrator](../api.md#manage-api-keys-as-a-namespaced-administrator).
- **Default landing page**: Namespaced users log in to the Dashboard normally and start on the **Overview** page. All menu items remain visible, and namespace-aware resource data is automatically filtered to their namespace.
- **License management**: Namespaced users do not see license notifications. License handling remains a responsibility of system administrators.

#### Role Semantics within a Namespace

The following descriptions assume that role-default scopes are used. Explicit scopes can further restrict the operations available to a user.

- **Administrator**: Full control (create, update, delete, and read) over namespace-aware resources in the assigned namespace.
- **Viewer**: Read-only access (equivalent to `GET` requests) to namespace-aware resources in the assigned namespace.

## Audit Logs

The **Audit Logs** page allows global administrators to configure audit logging for monitoring critical operational changes within the EMQX cluster in real time. Starting from EMQX 6.3.2, global administrators and global viewers can view audit log entries, while namespaced users cannot.

For a detailed overview of the Audit Log feature, see [Audit Log](./audit-log.md).

## API Keys

The **API Keys** page allows you to create and manage API keys for accessing the [HTTP API](../api.md). For instructions on creating and managing API keys, including role and scope assignment, see [Create API Keys](../api.md#create-api-keys).

## License

Click on **License** under the **System** menu on the left to access the License page. On this page, you can view the basic information of your current License, including the License connection quota usage, EMQX version, customer, and issue information.

Click **Update License** to upload your License Key. In the **License Settings** section, you can set the high and low watermark limits for the license connection quota usage. For more information about the license, see [Work with EMQX Enterprise License](../../get-started/deploy/license.md).

## SSO

The **SSO** page provides settings for the administrators to configure the SSO feature for user login management. For more information about the SSO feature, see [Single Sign-On (SSO)](./sso.md).

## Backup & Restore

The **Backup & Restore** page provides settings for backing up your operating data and configuration files. Global administrators can switch between **Global** and a specific Namespace to manage backup files in that scope. When a Namespace is selected, they can upload, download, delete, and restore backup files but cannot create a backup. For details, see [Backup and Restore](../backup-restore.md).

## Settings

To access the settings, click the gear icon in the upper-right corner of the Dashboard.

In the **Settings** menu, you can customize the Dashboard's language and theme:

- **Language**: Choose your preferred display language.
- **Theme**: Select between light and dark themes, or enable automatic synchronization with your operating system's theme. When sync is enabled, the theme will follow your OS settings, and manual selection will be disabled.

Additionally, the Settings menu includes a toggle to enable or disable the [AI SQL Generator](../../develop/data-integration/rule-get-started.md#generate-sql-from-a-description) feature on the **Rules** page.

<img src="./assets/settings_ee.png" alt="settings_ee" style="zoom:67%;" />
