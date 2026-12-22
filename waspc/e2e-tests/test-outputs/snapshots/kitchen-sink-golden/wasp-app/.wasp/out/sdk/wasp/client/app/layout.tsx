import {
  Children,
  cloneElement,
  isValidElement,
  StrictMode,
  type ReactNode,
  useSyncExternalStore,
} from "react";

const headElements = addBasePathToUrls(
  (
    <>
      <link rel='manifest' href='/manifest.json' />
<link rel='icon' href='/favicon.ico' />
    </>
  ).props.children,
);

export function Layout({
  children,
  isFallbackPage = false,
  clientAssets,
}: {
  children?: ReactNode;
  isFallbackPage?: boolean;
  clientAssets?: ReactNode;
}) {
  const shouldRenderAppContent = useShouldRenderAppContent(isFallbackPage);

  return (
    <StrictMode>
      <html lang="en">
        <head>
          <meta charSet="utf-8" />
          <meta
            name="viewport"
            content="minimum-scale=1, initial-scale=1, width=device-width, shrink-to-fit=no"
          />

          {headElements}

          <title>Wasp Kitchen Sink</title>

          {
            /*
              These tags load the client's code and styles, so the browser
              can hydrate the server's HTML.

              We only need them in the HTML from the server. Once the client is
              running this code, it doesn't need to load itself again (and
              could lead to duplication).

              Rendering them only on the server and not on the client would
              normally cause a hydration mismatch, but React skips erroring on
              server-only nodes if they are **direct children** of `<head>` and
              `<body>`, to support this kind of usecase. (See
              https://react.dev/reference/react-dom/static/prerenderToNodeStream)

              We'd usually inject the script via React prerender's
              `bootstrapModules` option, but that hardcodes `async` on it, which
              in dev races the `@vitejs/plugin-react` refresh preamble (see
              #4258).
            */
            clientAssets
          }
        </head>
        <body>
          <noscript>You need to enable JavaScript to run this app.</noscript>
          {shouldRenderAppContent ? children : null}
        </body>
      </html>
    </StrictMode>
  );
}

function useShouldRenderAppContent(isFallbackPage: boolean) {
  // We always want to render the content on the client.
  const getOnClient = () => true;

  // On the server, we only want to render the content if it's not a fallback page.
  const getOnServer = () => !isFallbackPage;

  const shouldRenderAppContent =
    // We use `useSyncExternalStore` because it allows us to have different
    // values on the server and client without hydration errors. The semantics
    // also match, as in this case the fallback status is the synchronous state
    // we are reading from, it just never changes after being first initialized.
    useSyncExternalStore(
      emptySubscribe,
      getOnClient,
      getOnServer,
    );

  return shouldRenderAppContent;
}

// The subscribe function is expected to only change when the store changes.
// Because our "store" is static, we make our function never change by putting
// it on the top.
function emptySubscribe() {
  const emptyUnsubscribe = () => {};
  return emptyUnsubscribe;
}

/**
 * Lets users write the URLs of their files in `public` without having to think
 * about where the app is served from.
 */
function addBasePathToUrls(elements: ReactNode): ReactNode {
  const isViteTransformingTheHtml = import.meta.env.SSR && import.meta.env.DEV;
  if (import.meta.env.BASE_URL === "/" || isViteTransformingTheHtml) {
    return elements;
  }

  return Children.map(elements, (element) => {
    if (!isValidElement<{ href?: unknown; src?: unknown }>(element)) {
      return element;
    }
    const { href, src } = element.props;
    return cloneElement(element, {
      ...(isRootRelativeUrl(href) && { href: addBasePath(href) }),
      ...(isRootRelativeUrl(src) && { src: addBasePath(src) }),
    });
  });
}

function isRootRelativeUrl(url: unknown): url is string {
  return typeof url === "string" && url.startsWith("/") && !url.startsWith("//");
}

function addBasePath(url: string): string {
  return import.meta.env.BASE_URL + url.slice(1);
}
