/**
 * Experimental. The pages your users see when they connect an agent to their
 * account through your app's [MCP server](https://wasp.sh/docs/advanced/mcp).
 *
 * Only available if your app sets `app.mcp`. Each page comes as a ready-made
 * component and as the hook it's built on, for building your own UI.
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
 * The consent screen agents send users to. Render it on the page that
 * `app.mcp.consentRoute` points to. It shows which agent is asking (and its
 * verified domain), what it may do, and lets the user allow or deny it.
 *
 * It refuses to work inside a frame, where another site could trick the user
 * into clicking.
 *
 * `appName` names your app in the screen's text. It defaults to your app's `title`.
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
 * @see [Add the consent page](https://wasp.sh/docs/advanced/mcp#2-add-the-consent-page)
 */
export declare function McpConsentForm(
  props: { appName?: string } & McpCustomizationOptions,
): JSX.Element;

/**
 * The logic of {@link McpConsentForm}, to build your own consent page. It reads
 * the authorization request from the page's query string, so call it on the
 * page that `app.mcp.consentRoute` points to.
 *
 * @see [Add the consent page](https://wasp.sh/docs/advanced/mcp#2-add-the-consent-page)
 */
export declare function useMcpConsent(): McpConsentState;

/**
 * The user's connected agents, each with a Disconnect button and, if the app
 * declares scopes, what it's allowed. It also shows {@link mcpServerUrl}, to
 * connect a new one. Render it on a page with `authRequired: true`.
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
 * @see [Letting users manage connections](https://wasp.sh/docs/advanced/mcp#letting-users-manage-connections)
 */
export declare function McpConnections(
  props: Pick<McpCustomizationOptions, "appearance">,
): JSX.Element;

/**
 * The logic of {@link McpConnections}, to build your own connections page:
 * the user's connections, and ways to change what each agent may do or
 * disconnect it.
 *
 * @see [Letting users manage connections](https://wasp.sh/docs/advanced/mcp#letting-users-manage-connections)
 */
export declare function useMcpConnections(): McpConnectionsState;

/** The URL users add to their agent to connect it to your app. */
export declare const mcpServerUrl: string;

/**
 * The page where users approve or deny a destructive tool call. Render it on
 * the page that `app.mcp.confirmRoute` points to. It reads the action from the
 * URL. Approving runs the tool right away, once.
 *
 * Like {@link McpConsentForm}, it refuses to work inside a frame.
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
 * @see [Confirming destructive actions](https://wasp.sh/docs/advanced/mcp#confirming-destructive-actions)
 */
export declare function McpConfirmAction(
  props: McpCustomizationOptions,
): JSX.Element;

/**
 * The logic of {@link McpConfirmAction}, to build your own confirm page. It
 * reads the action from the URL, so call it on the page that
 * `app.mcp.confirmRoute` points to.
 *
 * @see [Confirming destructive actions](https://wasp.sh/docs/advanced/mcp#confirming-destructive-actions)
 */
export declare function useMcpConfirmAction(): McpConfirmActionState;

export type {
  McpConfirmActionState,
  McpConnectionsData,
  McpConnectionsState,
  McpConsentState,
  McpCustomizationOptions,
};
