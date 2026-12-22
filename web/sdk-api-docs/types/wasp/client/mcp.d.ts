/**
 * Experimental. Client components and hooks for your app's
 * [MCP server](https://wasp.sh/docs/advanced/mcp).
 *
 * Only available if your app enables `app.mcp`. Each UI comes as a ready-made
 * component and an underlying hook for building a custom UI.
 *
 * @module
 */

import type {
  McpConfirmActionState,
  McpConnectionsData,
  McpConnectionsState,
  McpConsentState,
  McpCustomizationOptions,
} from "@wasp/lib-mcp/browser";
import type { JSX } from "react";

/**
 * The consent form that agents redirect users to when connecting. Render it on
 * the page configured in `app.mcp.consentRoute`. It shows which agent is
 * requesting access, its domain, and any requested scopes, and lets the user
 * allow or deny the connection.
 *
 * @component
 *
 * @param props Options to customize the form's text and appearance:
 * - `appName`: Overrides your app's `title` in the form text.
 * - `logo`: URL of your app's logo, shown at the top of the form.
 * - `appearance`: Color and font-size overrides matching the Auth UI.
 *
 * @example
 * ```tsx
 * import { McpConsentForm } from "wasp/client/mcp";
 *
 * export function ConsentPage() {
 *   return <McpConsentForm />;
 * }
 * ```
 *
 * @experimental
 * @see [Add the consent page](https://wasp.sh/docs/advanced/mcp#3-add-the-consent-page)
 */
export declare function McpConsentForm(
  props: { appName?: string } & McpCustomizationOptions,
): JSX.Element;

/**
 * Hook backing {@link McpConsentForm} for building a custom consent page.
 * Call it on the page configured in `app.mcp.consentRoute`, as it reads the
 * authorization request from the URL query string.
 *
 * @experimental
 * @see [Building your own UI with hooks](https://wasp.sh/docs/advanced/mcp#building-your-own-ui-with-hooks)
 */
export declare function useMcpConsent(): McpConsentState;

/**
 * Lists the user's connected agents with controls to disconnect them or adjust
 * their scopes, and displays {@link useMcpServerUrl | the MCP server's URL} so users can connect new
 * agents. Render it on a page with `authRequired: true`.
 *
 * @component
 *
 * @param props Options to customize the component's appearance:
 * - `appearance`: Color and font-size overrides matching the Auth UI.
 *
 * @example
 * ```tsx
 * import { McpConnections } from "wasp/client/mcp";
 *
 * export function ConnectionsPage() {
 *   return <McpConnections />;
 * }
 * ```
 *
 * @experimental
 * @see [Letting users manage connections](https://wasp.sh/docs/advanced/mcp#letting-users-manage-connections)
 */
export declare function McpConnections(
  props: Pick<McpCustomizationOptions, "appearance">,
): JSX.Element;

/**
 * Hook backing {@link McpConnections} for building a custom connections
 * management page. Returns the user's connected agents along with helpers to
 * update their scopes or disconnect them.
 *
 * @experimental
 * @see [Building your own UI with hooks](https://wasp.sh/docs/advanced/mcp#building-your-own-ui-with-hooks)
 */
export declare function useMcpConnections(): McpConnectionsState;

/**
 * The path where agents connect to your app's MCP server. It starts with
 * {@linkcode "client"!ClientConfig.apiUrl | config.apiUrl}. To show users the
 * full URL, use {@link useMcpServerUrl}.
 *
 * @experimental
 */
export declare const mcpServerUrl: string;

/**
 * Returns the URL users add to their agent to connect it to your app. It
 * starts with {@linkcode "client"!useApiUrl | useApiUrl()}, so it's safe to
 * render on prerendered pages.
 *
 * @example
 * ```tsx
 * import { useMcpServerUrl } from "wasp/client/mcp";
 *
 * export function ConnectAgent() {
 *   return <code>claude mcp add --transport http my-app {useMcpServerUrl()}</code>;
 * }
 * ```
 *
 * @experimental
 */
export declare function useMcpServerUrl(): string;

/**
 * Confirmation UI for approving or denying a destructive tool call. Render it
 * on the page configured in `app.mcp.confirmRoute`. Approving runs the tool
 * immediately.
 *
 * @component
 *
 * @param props Options to customize the component's appearance:
 * - `logo`: URL of your app's logo, shown at the top of the screen.
 * - `appearance`: Color and font-size overrides matching the Auth UI.
 *
 * @example
 * ```tsx
 * import { McpConfirmAction } from "wasp/client/mcp";
 *
 * export function ConfirmPage() {
 *   return <McpConfirmAction />;
 * }
 * ```
 *
 * @experimental
 * @see [Confirming destructive actions](https://wasp.sh/docs/advanced/mcp#confirming-destructive-actions)
 */
export declare function McpConfirmAction(
  props: McpCustomizationOptions,
): JSX.Element;

/**
 * Hook backing {@link McpConfirmAction} for building a custom confirmation
 * page. Call it on the page configured in `app.mcp.confirmRoute`, as it reads
 * the pending action from the URL.
 *
 * @experimental
 * @see [Building your own UI with hooks](https://wasp.sh/docs/advanced/mcp#building-your-own-ui-with-hooks)
 */
export declare function useMcpConfirmAction(): McpConfirmActionState;

/**
 * Styling options accepted by the MCP UI components ({@link McpConsentForm},
 * {@link McpConnections}, and {@link McpConfirmAction}), matching the
 * [Auth UI customization options](https://wasp.sh/docs/features/auth/ui):
 *
 * - `logo`: URL of your app's logo, displayed above the form.
 * - `appearance`: Color and font-size design token overrides (see {@link "client/auth"!CustomizationOptions | CustomizationOptions}).
 *
 * @example
 * ```tsx
 * import { McpConsentForm } from "wasp/client/mcp";
 *
 * export function ConsentPage() {
 *   return (
 *     <McpConsentForm
 *       appearance={{
 *         colors: {
 *           brand: "#ffbf00",
 *           brandAccent: "#e5ac00",
 *           submitButtonText: "white",
 *         },
 *       }}
 *     />
 *   );
 * }
 * ```
 *
 * @experimental
 * @see [Auth UI customization](https://wasp.sh/docs/features/auth/ui)
 */
export type { McpCustomizationOptions };

export type {
  McpConfirmActionState,
  McpConnectionsData,
  McpConnectionsState,
  McpConsentState,
};
