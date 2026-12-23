# wasp/client/mcp

Experimental. Client components and hooks for your app's
[MCP server](https://wasp.sh/docs/advanced/mcp).

Only available if your app enables `app.mcp`. Each UI comes as a ready-made
component and an underlying hook for building a custom UI.

## Type Aliases

### McpConfirmActionState {#mcpconfirmactionstate}

> **McpConfirmActionState** = `object`

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-action"></a> `action` | `UseQueryResult`\<[`PendingActionSummary`](#pendingactionsummary), `Error`\> |
| <a id="property-approve"></a> `approve` | () => `void` |
| <a id="property-deny"></a> `deny` | () => `void` |
| <a id="property-isapproveready"></a> `isApproveReady` | `boolean` |
| <a id="property-submission"></a> `submission` | [`SubmissionState`](#submissionstate) |

***

### McpConnectionsData {#mcpconnectionsdata}

> **McpConnectionsData** = [`McpAppEndpoints`](#mcpappendpoints)\[`"connections/list"`\]\[`"result"`\]

***

### McpConnectionsState {#mcpconnectionsstate}

> **McpConnectionsState** = `object`

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-busyclientids"></a> `busyClientIds` | `ReadonlySet`\<`string`\> |
| <a id="property-changeerror"></a> `changeError` | `Error` \| `null` |
| <a id="property-connections"></a> `connections` | `UseQueryResult`\<[`McpConnectionsData`](#mcpconnectionsdata), `Error`\> |
| <a id="property-revoke"></a> `revoke` | (`clientId`) => `Promise`\<`void`\> |
| <a id="property-updaterequireconfirmation"></a> `updateRequireConfirmation` | (`clientId`, `requireConfirmation`) => `Promise`\<`void`\> |
| <a id="property-updatescopes"></a> `updateScopes` | (`clientId`, `scopes`) => `Promise`\<`void`\> |

***

### McpConsentState {#mcpconsentstate}

> **McpConsentState** = `object`

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-approve-1"></a> `approve` | () => `void` |
| <a id="property-deny-1"></a> `deny` | () => `void` |
| <a id="property-isapproveready-1"></a> `isApproveReady` | `boolean` |
| <a id="property-request"></a> `request` | `UseQueryResult`\<[`AuthorizeRequest`](#authorizerequest), `Error`\> |
| <a id="property-requireconfirmation-1"></a> `requireConfirmation` | `boolean` |
| <a id="property-selectedscopes"></a> `selectedScopes` | `string`[] |
| <a id="property-setrequireconfirmation"></a> `setRequireConfirmation` | (`requireConfirmation`) => `void` |
| <a id="property-setselectedscopes"></a> `setSelectedScopes` | (`scopes`) => `void` |
| <a id="property-submission-1"></a> `submission` | [`SubmissionState`](#submissionstate) |

***

### McpCustomizationOptions {#mcpcustomizationoptions}

> **McpCustomizationOptions** = `Pick`\<[`CustomizationOptions`](auth.md#customizationoptions), `"logo"` \| `"appearance"`\>

Styling options accepted by the MCP UI components ([McpConsentForm](#mcpconsentform),
[McpConnections](#mcpconnections), and [McpConfirmAction](#mcpconfirmaction)), matching the
[Auth UI customization options](https://wasp.sh/docs/features/auth/ui):

- `logo`: URL of your app's logo, displayed above the form.
- `appearance`: Color and font-size design token overrides (see [CustomizationOptions](auth.md#customizationoptions)).

#### Example

```tsx
import { McpConsentForm } from "wasp/client/mcp";

export function ConsentPage() {
  return (
    <McpConsentForm
      appearance={{
        colors: {
          brand: "#ffbf00",
          brandAccent: "#e5ac00",
          submitButtonText: "white",
        },
      }}
    />
  );
}
```

#### Experimental

#### See

[Auth UI customization](https://wasp.sh/docs/features/auth/ui)

## Variables

### mcpServerUrl {#mcpserverurl}

> `const` **mcpServerUrl**: `string`

The URL users add to their agent to connect it to your app.

#### Experimental

## Functions

### useMcpConfirmAction() {#usemcpconfirmaction}

> **useMcpConfirmAction**(): [`McpConfirmActionState`](#mcpconfirmactionstate)

Hook backing [McpConfirmAction](#mcpconfirmaction) for building a custom confirmation
page. Call it on the page configured in `app.mcp.confirmRoute`, as it reads
the pending action from the URL.

#### Returns

[`McpConfirmActionState`](#mcpconfirmactionstate)

#### Experimental

#### See

[Building your own UI with hooks](https://wasp.sh/docs/advanced/mcp#building-your-own-ui-with-hooks)

***

### useMcpConnections() {#usemcpconnections}

> **useMcpConnections**(): [`McpConnectionsState`](#mcpconnectionsstate)

Hook backing [McpConnections](#mcpconnections) for building a custom connections
management page. Returns the user's connected agents along with helpers to
update their scopes or disconnect them.

#### Returns

[`McpConnectionsState`](#mcpconnectionsstate)

#### Experimental

#### See

[Building your own UI with hooks](https://wasp.sh/docs/advanced/mcp#building-your-own-ui-with-hooks)

***

### useMcpConsent() {#usemcpconsent}

> **useMcpConsent**(): [`McpConsentState`](#mcpconsentstate)

Hook backing [McpConsentForm](#mcpconsentform) for building a custom consent page.
Call it on the page configured in `app.mcp.consentRoute`, as it reads the
authorization request from the URL query string.

#### Returns

[`McpConsentState`](#mcpconsentstate)

#### Experimental

#### See

[Building your own UI with hooks](https://wasp.sh/docs/advanced/mcp#building-your-own-ui-with-hooks)

## Components

### \<McpConfirmAction\> {#mcpconfirmaction}

> **McpConfirmAction**(`props`): `Element`

Confirmation UI for approving or denying a destructive tool call. Render it
on the page configured in `app.mcp.confirmRoute`. Approving runs the tool
immediately.

#### Parameters

##### props

[`McpCustomizationOptions`](#mcpcustomizationoptions)

Options to customize the component's appearance:
- `logo`: URL of your app's logo, shown at the top of the screen.
- `appearance`: Color and font-size overrides matching the Auth UI.

#### Returns

`Element`

#### Example

```tsx
import { McpConfirmAction } from "wasp/client/mcp";

export function ConfirmPage() {
  return <McpConfirmAction />;
}
```

#### Experimental

#### See

[Confirming destructive actions](https://wasp.sh/docs/advanced/mcp#confirming-destructive-actions)

***

### \<McpConnections\> {#mcpconnections}

> **McpConnections**(`props`): `Element`

Lists the user's connected agents with controls to disconnect them or adjust
their scopes, and displays [mcpServerUrl](#mcpserverurl) so users can connect new
agents. Render it on a page with `authRequired: true`.

#### Parameters

##### props

`Pick`\<[`McpCustomizationOptions`](#mcpcustomizationoptions), `"appearance"`\>

Options to customize the component's appearance:
- `appearance`: Color and font-size overrides matching the Auth UI.

#### Returns

`Element`

#### Example

```tsx
import { McpConnections } from "wasp/client/mcp";

export function ConnectionsPage() {
  return <McpConnections />;
}
```

#### Experimental

#### See

[Letting users manage connections](https://wasp.sh/docs/advanced/mcp#letting-users-manage-connections)

***

### \<McpConsentForm\> {#mcpconsentform}

> **McpConsentForm**(`props`): `Element`

The consent form that agents redirect users to when connecting. Render it on
the page configured in `app.mcp.consentRoute`. It shows which agent is
requesting access, its domain, and any requested scopes, and lets the user
allow or deny the connection.

#### Parameters

##### props

`object` & [`McpCustomizationOptions`](#mcpcustomizationoptions)

Options to customize the form's text and appearance:
- `appName`: Overrides your app's `title` in the form text.
- `logo`: URL of your app's logo, shown at the top of the form.
- `appearance`: Color and font-size overrides matching the Auth UI.

#### Returns

`Element`

#### Example

```tsx
import { McpConsentForm } from "wasp/client/mcp";

export function ConsentPage() {
  return <McpConsentForm />;
}
```

#### Experimental

#### See

[Add the consent page](https://wasp.sh/docs/advanced/mcp#3-add-the-consent-page)

## Referenced Types

### ActionDescription {#actiondescription}

> **ActionDescription** = `object`

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-details"></a> `details?` | `string` |
| <a id="property-title"></a> `title` | `string` |

***

### ActionId {#actionid}

> **ActionId** = [`Branded`](#branded)\<`string`, `"ActionId"`\>

***

### ActionIdBody {#actionidbody}

> **ActionIdBody** = `z.input`\<*typeof* [`actionIdBodySchema`](#actionidbodyschema)\>

***

### ApproveAuthorizationBody {#approveauthorizationbody}

> **ApproveAuthorizationBody** = `z.input`\<*typeof* [`approveAuthorizationBodySchema`](#approveauthorizationbodyschema)\>

***

### AuthorizeDescribeResult {#authorizedescriberesult}

> **AuthorizeDescribeResult** = [`AuthorizeRequest`](#authorizerequest) \| [`RedirectableAuthorizeError`](#redirectableauthorizeerror)

***

### AuthorizeErrorCode {#authorizeerrorcode}

> **AuthorizeErrorCode** = `"invalid_request"` \| `"unsupported_response_type"` \| `"invalid_scope"` \| `"invalid_target"` \| `"access_denied"`

***

### AuthorizeQueryBody {#authorizequerybody}

> **AuthorizeQueryBody** = `z.input`\<*typeof* [`authorizeQueryBodySchema`](#authorizequerybodyschema)\>

***

### AuthorizeRedirect {#authorizeredirect}

> **AuthorizeRedirect** = `object`

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-redirectto"></a> `redirectTo` | `string` |

***

### AuthorizeRequest {#authorizerequest}

> **AuthorizeRequest** = `object`

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-clienthost"></a> `clientHost` | `string` |
| <a id="property-clientid"></a> `clientId` | `string` |
| <a id="property-clientname"></a> `clientName` | `string` |
| <a id="property-existingconnection"></a> `existingConnection` | \{ `requireConfirmation`: `boolean`; `scopes`: `string`[]; \} \| `null` |
| <a id="property-ok"></a> `ok` | `true` |
| <a id="property-requestedscopes"></a> `requestedScopes` | `string`[] |
| <a id="property-scopes"></a> `scopes` | [`ScopeOption`](#scopeoption)[] |

***

### Brand {#brand}

> **Brand**\<`B`\> = `object`

#### Type Parameters

##### B {#b}

`B`

#### Properties

| Property | Modifier | Type |
| ------ | ------ | ------ |
| <a id="property-___brand"></a> `[___brand]` | `readonly` | `B` |

***

### Branded {#branded}

> **Branded**\<`T`, `B`\> = `T` & [`Brand`](#brand)\<`B`\>

#### Type Parameters

##### T {#t}

`T`

##### B {#b-1}

`B`

***

### ClientId {#clientid}

> **ClientId** = [`Branded`](#branded)\<`string`, `"ClientId"`\>

***

### ConnectionSummary {#connectionsummary}

> **ConnectionSummary** = `object`

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-clienthost-1"></a> `clientHost` | `string` |
| <a id="property-clientid-1"></a> `clientId` | `string` |
| <a id="property-clientname-1"></a> `clientName` | `string` |
| <a id="property-createdat"></a> `createdAt` | `string` |
| <a id="property-lastusedat"></a> `lastUsedAt` | `string` \| `null` |
| <a id="property-requestedscopes-1"></a> `requestedScopes` | `string`[] |
| <a id="property-requireconfirmation"></a> `requireConfirmation` | `boolean` |
| <a id="property-scopes-1"></a> `scopes` | `string`[] |

***

### JsonValue {#jsonvalue}

> **JsonValue** = `string` \| `number` \| `boolean` \| `null` \| [`JsonValue`](#jsonvalue)[] \| \{\[`key`: `string`\]: [`JsonValue`](#jsonvalue); \}

***

### McpAppEndpoints {#mcpappendpoints}

> **McpAppEndpoints** = `object`

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-actionsapprove"></a> `actions/approve` | `object` |
| `actions/approve.body` | [`ActionIdBody`](#actionidbody) |
| `actions/approve.result` | [`PendingActionSummary`](#pendingactionsummary) |
| <a id="property-actionsdeny"></a> `actions/deny` | `object` |
| `actions/deny.body` | [`ActionIdBody`](#actionidbody) |
| `actions/deny.result` | [`PendingActionSummary`](#pendingactionsummary) |
| <a id="property-actionsget"></a> `actions/get` | `object` |
| `actions/get.body` | [`ActionIdBody`](#actionidbody) |
| `actions/get.result` | [`PendingActionSummary`](#pendingactionsummary) |
| <a id="property-authorizeapprove"></a> `authorize/approve` | `object` |
| `authorize/approve.body` | [`ApproveAuthorizationBody`](#approveauthorizationbody) |
| `authorize/approve.result` | [`AuthorizeRedirect`](#authorizeredirect) |
| <a id="property-authorizedeny"></a> `authorize/deny` | `object` |
| `authorize/deny.body` | [`AuthorizeQueryBody`](#authorizequerybody) |
| `authorize/deny.result` | [`AuthorizeRedirect`](#authorizeredirect) |
| <a id="property-authorizedescribe"></a> `authorize/describe` | `object` |
| `authorize/describe.body` | [`AuthorizeQueryBody`](#authorizequerybody) |
| `authorize/describe.result` | [`AuthorizeDescribeResult`](#authorizedescriberesult) |
| <a id="property-connectionslist"></a> `connections/list` | `object` |
| `connections/list.body` | `Record`\<`string`, `never`\> |
| `connections/list.result` | `object` |
| `connections/list.result.connections` | [`ConnectionSummary`](#connectionsummary)[] |
| `connections/list.result.scopes` | [`ScopeOption`](#scopeoption)[] |
| <a id="property-connectionsrevoke"></a> `connections/revoke` | `object` |
| `connections/revoke.body` | [`RevokeConnectionBody`](#revokeconnectionbody) |
| `connections/revoke.result` | `Record`\<`string`, `never`\> |
| <a id="property-connectionsupdate"></a> `connections/update` | `object` |
| `connections/update.body` | [`UpdateConnectionBody`](#updateconnectionbody) |
| `connections/update.result` | [`ConnectionSummary`](#connectionsummary) |

***

### PendingActionOutcome {#pendingactionoutcome}

> **PendingActionOutcome** = \{ `ok`: `true`; `result`: [`JsonValue`](#jsonvalue); \} \| \{ `error`: [`ToolError`](#toolerror); `ok`: `false`; \}

***

### PendingActionSummary {#pendingactionsummary}

> **PendingActionSummary** = [`PendingActionSummaryBase`](#pendingactionsummarybase) & (\{ `status`: `"pending"`; \} \| \{ `outcome`: [`PendingActionOutcome`](#pendingactionoutcome) \| `null`; `status`: `"approved"`; \} \| \{ `status`: `"denied"`; \} \| \{ `status`: `"expired"`; \})

***

### PendingActionSummaryBase {#pendingactionsummarybase}

> **PendingActionSummaryBase** = `object`

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-args"></a> `args` | [`JsonValue`](#jsonvalue) |
| <a id="property-clienthost-2"></a> `clientHost` | `string` |
| <a id="property-clientname-2"></a> `clientName` | `string` |
| <a id="property-expiresat"></a> `expiresAt` | `string` |
| <a id="property-id"></a> `id` | `string` |
| <a id="property-summary"></a> `summary` | [`ActionDescription`](#actiondescription) |
| <a id="property-toolname"></a> `toolName` | `string` |
| <a id="property-tooltitle"></a> `toolTitle` | `string` |

***

### RedirectableAuthorizeError {#redirectableauthorizeerror}

> **RedirectableAuthorizeError** = `object`

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-error"></a> `error` | [`AuthorizeErrorCode`](#authorizeerrorcode) |
| <a id="property-errordescription"></a> `errorDescription` | `string` |
| <a id="property-ok-1"></a> `ok` | `false` |
| <a id="property-redirectto-1"></a> `redirectTo` | `string` |

***

### RevokeConnectionBody {#revokeconnectionbody}

> **RevokeConnectionBody** = `z.input`\<*typeof* [`revokeConnectionBodySchema`](#revokeconnectionbodyschema)\>

***

### ScopeOption {#scopeoption}

> **ScopeOption** = `object`

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-description"></a> `description?` | `string` |
| <a id="property-implies"></a> `implies` | `string`[] |
| <a id="property-label"></a> `label` | `string` |
| <a id="property-scope"></a> `scope` | `string` |

***

### SubmissionState {#submissionstate}

> **SubmissionState** = \{ `status`: `"idle"`; \} \| \{ `status`: `"submitting"`; \} \| \{ `error`: `Error`; `status`: `"error"`; \}

***

### ToolError {#toolerror}

> **ToolError** = `object`

#### Properties

| Property | Type |
| ------ | ------ |
| <a id="property-code"></a> `code` | [`ToolErrorCode`](#toolerrorcode) |
| <a id="property-message"></a> `message` | `string` |
| <a id="property-nextstep"></a> `nextStep?` | `string` |

***

### ToolErrorCode {#toolerrorcode}

> **ToolErrorCode** = `"invalid_input"` \| `"unauthorized"` \| `"forbidden"` \| `"not_found"` \| `"conflict"` \| `"rate_limited"` \| `"unknown_outcome"` \| `"internal"` \| `"error"`

***

### UpdateConnectionBody {#updateconnectionbody}

> **UpdateConnectionBody** = `z.input`\<*typeof* [`updateConnectionBodySchema`](#updateconnectionbodyschema)\>

***

### actionIdBodySchema {#actionidbodyschema}

> `const` **actionIdBodySchema**: `z.ZodObject`\<\{ `actionId`: `z.ZodPipe`\<`z.ZodString`, `z.ZodTransform`\<[`ActionId`](#actionid), `string`\>\>; \}, `z.core.$strip`\>

***

### approveAuthorizationBodySchema {#approveauthorizationbodyschema}

> `const` **approveAuthorizationBodySchema**: `z.ZodObject`\<\{ `query`: `z.ZodString`; `requireConfirmation`: `z.ZodBoolean`; `scopes`: `z.ZodArray`\<`z.ZodString`\>; \}, `z.core.$strip`\>

***

### authorizeQueryBodySchema {#authorizequerybodyschema}

> `const` **authorizeQueryBodySchema**: `z.ZodObject`\<\{ `query`: `z.ZodString`; \}, `z.core.$strip`\>

***

### revokeConnectionBodySchema {#revokeconnectionbodyschema}

> `const` **revokeConnectionBodySchema**: `z.ZodObject`\<\{ `clientId`: `z.ZodPipe`\<`z.ZodString`, `z.ZodTransform`\<[`ClientId`](#clientid), `string`\>\>; \}, `z.core.$strip`\>

***

### updateConnectionBodySchema {#updateconnectionbodyschema}

> `const` **updateConnectionBodySchema**: `z.ZodObject`\<\{ `clientId`: `z.ZodPipe`\<`z.ZodString`, `z.ZodTransform`\<[`ClientId`](#clientid), `string`\>\>; `requireConfirmation`: `z.ZodOptional`\<`z.ZodBoolean`\>; `scopes`: `z.ZodOptional`\<`z.ZodArray`\<`z.ZodString`\>\>; \}, `z.core.$strip`\>
