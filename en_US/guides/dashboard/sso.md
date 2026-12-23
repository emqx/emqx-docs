# Single Sign-On (SSO)

Single Sign-On (SSO) is an authentication mechanism that allows users to log in to multiple applications or systems using a single set of credentials, such as a username and password, without the need for separate authentication in each application. When EMQX Dashboard enables the SSO feature, users can conveniently log in to the EMQX Dashboard using their enterprise account credentials. Organizations can centrally manage user identities and permissions and simplify their user management processes. This feature enhances the security of enterprise data and systems while ensuring user convenience.

EMQX implements SSO functionality based on Lightweight Directory Access Protocol (LDAP), the Security Assertion Markup Language (SAML) 2.0 standard, and OpenID Connect (OIDC), supporting integration with mainstream identity services such as [OpenLDAP](https://www.openldap.org/), [Azure AD (Microsoft Entra ID)](https://azure.microsoft.com/en-in/products/active-directory), [Okta](https://www.okta.com/), [OneLogin](https://www.onelogin.com/), and more.

## LDAP-Based SSO

EMQX Dashboard allows you to integrate LDAP for SSO. LDAP is an application-layer protocol to access and maintain distributed directory information services. It is a common authentication and authorization protocol for SSO solutions in enterprise environments.

EMQX sends the user's LDAP credentials to the directory server for validation when using LDAP SSO. Upon successful validation, it creates user session information and logs the user into the Dashboard.

## SAML-Based SSO

EMQX Dashboard allows you to integrate Identity Provider (IdP) services that support SAML for SSO. SAML is an XML-based open standard data format widely used in enterprise environments for SSO solutions.

With SAML SSO, users only need to authenticate themselves once with the Identity Provider. The Identity Provider generates a SAML assertion containing user information and sends it to the EMQX Dashboard. Upon receiving and successfully verifying the SAML assertion, EMQX Dashboard creates user session information and logs the user into the Dashboard. SAML provides the capability for cross-domain authentication and authorization, supporting seamless integration between multiple applications. Enterprises can easily incorporate EMQX into their existing SAML identity systems, enabling users to access EMQX services conveniently and securely.

## OIDC-Based SSO

EMQX Dashboard allows you to integrate Identity Provider (IdP) services that support OIDC for SSO. OIDC is an identity layer built on top of the OAuth 2.0 protocol, providing a standardized way to verify user identity and obtain user information.

With OIDC SSO, users authenticate with the Identity Provider, which returns an ID token containing user information to the EMQX Dashboard. Upon receiving and successfully validating the ID token, EMQX Dashboard creates user session information and logs the user into the Dashboard. OIDC provides a modern, RESTful approach to authentication, making it easy to integrate with contemporary identity services.

## Configuration and Usage Workflow

1. Administrators configure and enable SSO in the Dashboard. Once configured, the EMQX Dashboard displays an SSO entry point on the login page.
2. User information is configured on the Identity Provider (IdP) side.
3. Users are guided to choose different Single Sign-On methods on the Dashboard login page.
4. After a successful login, EMQX Dashboard creates a session based on user information, allowing users to access the Dashboard. If `force_mfa` is enabled for the backend, users are also required to complete TOTP verification before the session is issued.
5. Administrators assign roles and permissions to different users. Users can access corresponding resources after refreshing their login.

## Remove an SSO User

When an SSO user successfully authenticates with the identity provider, EMQX automatically creates a Dashboard account if one does not already exist. Deleting the account in EMQX alone does not prevent future logins. EMQX recreates the account the next time the user successfully authenticates with the identity provider.

To revoke an SSO user's access to the Dashboard:

1. Disable the user account in the LDAP directory or at the SAML or OIDC identity provider. Alternatively, remove the user from the group that grants access to EMQX or unassign the EMQX application from the user.
2. In the Dashboard, go to **System** -> **Users** and delete the SSO user, or run the following CLI command:

   ```bash
   emqx ctl admins del <Username> <Backend>
   ```

   `<Backend>` is `ldap`, `saml` or `oidc`.

::: warning Important Notice
Deleting an SSO user also ends the user's existing Dashboard sessions starting with EMQX 6.0.6, 6.1.7, 6.2.5, and 6.3.5 in their respective release series. In earlier patch versions of each series, existing sessions may remain active after deletion.
:::

## MFA for SSO Users

Starting from EMQX 5.10, you can require SSO users to complete a TOTP second factor at login by enabling `force_mfa` on each SSO backend. For details, see [Forced MFA for SSO Users](../multi-factor-authn/multi-factor-authentication.md#forced-mfa-for-sso-users).

## Configuration Examples

Below are configuration examples for each SSO method:

- [Configure LDAP Single Sign-On](./sso-ldap.md)
- [Configure SAML Single Sign-On](./sso-saml.md)
- [Configure OIDC Single Sign-On](./sso-oidc.md)
