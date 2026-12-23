# wasp/client/router

Type-safe links and URLs for the
[routes](https://wasp.sh/docs/features/pages-and-routes) you declare in your
Wasp Spec.

Wasp generates the [routes](#routes) object and the types of [Link](#link)'s and
[NavLink](#navlink)'s props from your app's routes, so linking to a route that
doesn't exist, or passing the wrong params, is a type error.

## Type Aliases

### LinkProps {#linkprops}

> **LinkProps** = `Omit`\<`RouterLinkProps` & `RefAttributes`\<`HTMLAnchorElement`\>, `"to"`\> & [`RouteLinkProps`](#routelinkprops)

The props of the [Link](#link) component.

Use this type to build your own component on top of `Link` while keeping
its type safety.

#### Example

```tsx
import { Link, type LinkProps } from "wasp/client/router";

export function ButtonLink({ className, ...linkProps }: LinkProps) {
  return <Link {...linkProps} className={`button ${className ?? ""}`} />;
}
```

***

### NavLinkProps {#navlinkprops}

> **NavLinkProps** = `Omit`\<`RouterNavLinkProps` & `RefAttributes`\<`HTMLAnchorElement`\>, `"to"`\> & [`RouteLinkProps`](#routelinkprops)

The props of the [NavLink](#navlink) component.

Use this type to build your own component on top of `NavLink` while keeping
its type safety.

## Variables

### routes {#routes}

> `const` **routes**: \{\[`routeName`: `string`\]: [`RouteEntry`](#routeentry); \}

One [RouteEntry](#routeentry) for each route in your Wasp Spec, under the route's
name.

Use it to build a route's URL from your own code, for example to navigate
after a form submits.

For routes declared like this:

```ts
route("RootRoute", "/", page(MainPage)),
route("DetailRoute", "/task/:id/:userId?", page(DetailPage)),
route("OptionalRoute", "/task/:id/details?", page(TaskPage)),
route("CatchAllRoute", "/pages/*", page(CatchAllPage)),
```

Wasp generates `routes` with these `build` functions:

```ts
routes.RootRoute.build(options?: {
  search?: Search;
  hash?: string;
});

routes.DetailRoute.build(options: {
  params: { id: ParamValue; userId?: ParamValue };
  search?: Search;
  hash?: string;
});

routes.OptionalRoute.build(options: {
  path: "/task/:id/details" | "/task/:id";
  params: { id: ParamValue };
  search?: Search;
  hash?: string;
});

routes.CatchAllRoute.build(options: {
  params: { "*": ParamValue };
  search?: Search;
  hash?: string;
});
```

#### Index Signature

\[`routeName`: `string`\]: [`RouteEntry`](#routeentry)

#### Example

```tsx
import { useNavigate } from "react-router";
import { routes } from "wasp/client/router";

export function NewPhotoForm() {
  const navigate = useNavigate();

  async function handleSubmit() {
    const photoId = await uploadPhoto(); // your upload logic
    navigate(routes.PhotoRoute.build({ params: { photoId } }));
  }

  // ...
}
```

#### See

[Navigating between pages](https://wasp.sh/docs/features/pages-and-routes#link-component)

## Components

### \<Link\> {#link}

> **Link**(`props`): `Element`

A link to one of your app's routes.

It behaves the same as
[React Router's `Link`](https://reactrouter.com/8.5.3/api/components/Link)
and accepts all of its props, but `to` must be a route path from your
Wasp Spec, and `params` must match the params in that path.

#### Parameters

##### props

[`LinkProps`](#linkprops)

#### Returns

`Element`

#### Example

```tsx
import { Link } from "wasp/client/router";

export function PhotoCard({ photoId }: { photoId: string }) {
  return (
    <Link to="/photo/:photoId" params={{ photoId }} search={{ size: "large" }}>
      Photo {photoId}
    </Link>
  );
}
```

#### See

[Navigating between pages](https://wasp.sh/docs/features/pages-and-routes#link-component)

***

### \<NavLink\> {#navlink}

> **NavLink**(`props`): `Element`

A link to one of your app's routes that knows whether it's active or
pending.

It behaves the same as
[React Router's `NavLink`](https://reactrouter.com/8.5.3/api/components/NavLink)
and accepts all of its props, with the same `to`, `params`, `search`, and
`hash` props as [Link](#link). Use it when the current page should be
highlighted, or to show a spinner during a pending navigation.

The most useful React Router props are:

- `className`, `style`, and `children`: besides regular values, these can be
  functions. `NavLink` calls them with an object describing the link's state
  and uses what they return. The object has these fields:
  - `isActive`: the link points to the current page.
  - `isPending`: the user clicked the link, and the page is still loading.
  - `isTransitioning`: a
    [view transition](https://reactrouter.com/8.5.3/how-to/view-transitions)
    to the page is in progress.
- `end: boolean`: by default, a link is also active on nested paths. For
  example, a link to `/tasks` is active on `/tasks/123`. Set `end` to only
  make it active on its exact path.
- `caseSensitive: boolean`: by default, the link ignores letter case when
  checking if it's active. Set `caseSensitive` to take case into account.

#### Parameters

##### props

[`NavLinkProps`](#navlinkprops)

#### Returns

`Element`

#### Example

```tsx
import { NavLink } from "wasp/client/router";

export function Navigation() {
  return (
    <nav>
      <NavLink
        to="/tasks"
        className={({ isActive }) =>
          isActive ? "font-bold text-blue-600" : "text-gray-600"
        }
      >
        Tasks
      </NavLink>
    </nav>
  );
}
```

#### See

[Reacting to navigation state with `NavLink`](https://wasp.sh/docs/features/pages-and-routes#reacting-to-navigation-state-with-navlink)

## Referenced Types

### Params {#params}

> **Params** = \{\[`name`: `string`\]: [`ParamValue`](#paramvalue); \}

#### Index Signature

\[`name`: `string`\]: [`ParamValue`](#paramvalue)

***

### ParamValue {#paramvalue}

> **ParamValue** = `string` \| `number`

***

### RouteBuildOptions {#routebuildoptions}

> **RouteBuildOptions** = `object`

The options for building the URL of a route with [RouteEntry.build](#build).

#### Properties

| Property | Type | Description |
| ------ | ------ | ------ |
| <a id="property-hash"></a> `hash?` | `string` | The hash (fragment) of the URL. |
| <a id="property-params"></a> `params?` | [`Params`](#params) | The values for the params in the route's path, in the same form as [RouteLinkProps.params](#property-params-1). Required if the path contains params. |
| <a id="property-path"></a> `path?` | `string` | Which variant of the path to build. Required (and only accepted) if the route's path has optional static segments. See [RouteLinkProps.to](#property-to-1) for the values it takes. |
| <a id="property-search"></a> `search?` | [`Search`](#search) | The search params (query string), in the same shapes as [RouteLinkProps.search](#property-search-1). |

***

### RouteEntry {#routeentry}

> **RouteEntry** = `object`

The entry that Wasp generates in [routes](#routes) for each route in your Wasp
Spec.

#### Properties

| Property | Modifier | Type | Description |
| ------ | ------ | ------ | ------ |
| <a id="property-to"></a> `to` | `readonly` | `string` | The route's path, as declared in your Wasp Spec, e.g. `"/task/:id"`. |

#### Methods

##### build() {#build}

> **build**(`options?`): `string`

Builds the URL of the route, filling in its params, search params, and
hash.

`options` is optional only if the route's path has no params and no
optional static segments.

###### Parameters

###### options?

[`RouteBuildOptions`](#routebuildoptions)

###### Returns

`string`

The URL, e.g. `"/task/42?tab=comments#notes"`.

***

### RouteLinkProps {#routelinkprops}

> **RouteLinkProps** = `object`

The props that pick which route a [Link](#link) or [NavLink](#navlink) points to,
and how to fill in its URL.

#### Properties

| Property | Type | Description |
| ------ | ------ | ------ |
| <a id="property-hash-1"></a> `hash?` | `string` | The hash (fragment) of the URL, e.g. `"comments"` becomes `#comments`. |
| <a id="property-params-1"></a> `params?` | [`Params`](#params) | The values for the params in the path, e.g. `{ id: 1 }` for `/task/:id`. Required if the path contains params. You can leave out optional params (`:userId?`). For a splat path like `/pages/*`, pass the matched rest of the path as `{ "*": "some/path" }`. |
| <a id="property-search-1"></a> `search?` | [`Search`](#search) | The search params (query string), in any shape the [`URLSearchParams`](https://developer.mozilla.org/en-US/docs/Web/API/URLSearchParams/URLSearchParams) constructor accepts. For example, `{ sortBy: "date" }` becomes `?sortBy=date`. |
| <a id="property-to-1"></a> `to` | `string` | The path of one of the routes in your Wasp Spec, exactly as you declared it, e.g. `"/task/:id"`. If the path has optional static segments, pass one of the paths that include or exclude them. For example, if the path is `/task/:id/details?`, pass either `/task/:id/details` or `/task/:id`. |

***

### Search {#search}

> **Search** = `string`[][] \| `Record`\<`string`, `string`\> \| `string` \| `URLSearchParams`
