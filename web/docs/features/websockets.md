---
title: "WebSockets: Socket.IO on client and server in Wasp"
sidebar_label: WebSockets
description: "Add WebSockets to a Wasp app with Socket.IO: enable webSocket in the spec, write an events handler and use the useSocket and useSocketListener hooks."
---

import { CardLink } from '@site/src/components/CardLink';
import { ShowForTs } from '@site/src/components/TsJsHelpers';

# WebSockets

Wasp provides a fully integrated WebSocket experience by utilizing [Socket.IO](https://socket.io/) on the client and server.

We handle making sure your URLs are correctly set up, and provide useful `useSocket` and `useSocketListener` abstractions for use in React components.

To get started, you need to:

1. Define your WebSocket logic on the server.
2. Enable WebSockets in your Wasp file, and connect it with your server logic.
3. Use WebSockets on the client, in React, via `useSocket` and `useSocketListener`.
4. Optionally, type the WebSocket events and payloads for full-stack type safety.

Let's go through setting up WebSockets step by step, starting with enabling WebSockets in your Wasp file.

## Turn On WebSockets in Your Wasp File

We specify that we are using WebSockets by adding `webSocket` to our `app` and providing the required `fn`. You can optionally change the auto-connect behavior.

```ts title="main.wasp.ts"
import { app } from "@wasp/spec";
import { webSocketFn } from "./src/webSocket" with { type: "ref" };

export default app({
  name: "myApp",
  webSocket: {
    fn: webSocketFn,
    autoConnect: true, // optional, default: true
  },
  // ...
});
```

## Defining the Events Handler

Let's define the WebSockets server with all of the events and handler functions.

<ShowForTs>
  :::info Full-stack type safety
  Check this out: we'll define the event types and payloads on the server, and they will be **automatically exposed on the client**. This helps you avoid mistakes when emitting events or handling them.
  :::
</ShowForTs>

### `webSocketFn` Function {#websocketfn}

On the server, you will get the Socket.IO `io: Server` argument and `context` for your WebSocket function. The `context` object gives you access to all of the entities from your Wasp app.

You can use this `io` object to register callbacks for all the regular [Socket.IO events](https://socket.io/docs/v4/server-api/). Also, if a user is logged in, you will have a `socket.data.user` on the server.

This is how we can define our `webSocketFn` function:

<Tabs groupId="js-ts">
  <TabItem value="js" label="JavaScript">
    ```js title="src/webSocket.js"
    import { v4 as uuidv4 } from "uuid";

    export const webSocketFn = (io, context) => {
      io.on("connection", (socket) => {
        const username = socket.data.user?.getFirstProviderUserId() ?? "Unknown";
        console.log("a user connected: ", username);

        socket.on("chatMessage", async (msg) => {
          console.log("message: ", msg);
          io.emit("chatMessage", { id: uuidv4(), username, text: msg });
          // You can also use your entities here:
          // await context.entities.SomeEntity.create({ someField: msg })
        });
      });
    };
    ```
  </TabItem>

  <TabItem value="ts" label="TypeScript">
    ```ts title="src/webSocket.ts"
    import { v4 as uuidv4 } from "uuid";
    import {
      type WebSocketDefinition,
      type WaspSocketData,
    } from "wasp/server/webSocket";

    export const webSocketFn: WebSocketFn = (io, context) => {
      io.on("connection", (socket) => {
        const username = socket.data.user?.getFirstProviderUserId() ?? "Unknown";
        console.log("a user connected: ", username);

        socket.on("chatMessage", async (msg) => {
          console.log("message: ", msg);
          io.emit("chatMessage", { id: uuidv4(), username, text: msg });
          // You can also use your entities here:
          // await context.entities.SomeEntity.create({ someField: msg })
        });
      });
    };

    // Typing our WebSocket function with the events and payloads
    // allows us to get type safety on the client as well

    type WebSocketFn = WebSocketDefinition<
      ClientToServerEvents,
      ServerToClientEvents,
      InterServerEvents,
      SocketData
    >;

    interface ServerToClientEvents {
      chatMessage: (msg: { id: string; username: string; text: string }) => void;
    }

    interface ClientToServerEvents {
      chatMessage: (msg: string) => void;
    }

    interface InterServerEvents {}

    // Data that is attached to the socket.
    // NOTE: Wasp automatically sends the user's session with the connection,
    // and if it's valid, the server adds the user to the socket.
    interface SocketData extends WaspSocketData {}
    ```
  </TabItem>
</Tabs>

If you use Socket.IO features that need the HTTP server, note that `io.httpServer` isn't the server that handles your app's requests.

### Errors in Event Listeners

Wasp logs an error in one of your event listeners and passes it to your [`server.onError`](../advanced/server-customization/server-config.md#handling-unexpected-errors) function with the `"process"` source. After an error in an `async` listener the server keeps running, but an error thrown in a regular listener stops it. To keep a failing listener from stopping the server, make it `async` or catch its errors.

## Using the WebSocket On The Client

<ShowForTs>
  :::info Full-stack type safety
  All the hooks we use are typed with the events and payloads you defined on the server. VS Code will give you autocomplete for the events and payloads, and you will get type errors if you make a mistake.
  :::
</ShowForTs>

### The `useSocket` Hook

Client access to WebSockets is provided by the `useSocket` hook. It returns:

- `socket: Socket` for sending and receiving events.
- `isConnected: boolean` for showing a display of the Socket.IO connection status.
  - Note: Wasp automatically connects and establishes a WebSocket connection from the client to the server by default, so you do not need to explicitly `socket.connect()` or `socket.disconnect()`.
  - If you set `autoConnect: false` in your Wasp file, then you should call these as needed.

All components using `useSocket` share the same underlying `socket`.

### The `useSocketListener` Hook

Additionally, there is a `useSocketListener: (event, callback) => void` hook which is used for registering event handlers. It takes care of unregistering the handler on unmount.

<Tabs groupId="js-ts">
  <TabItem value="js" label="JavaScript">
    ```jsx title="src/ChatPage.jsx"
    import React, { useState } from "react";
    import { useSocket, useSocketListener } from "wasp/client/webSocket";

    export const ChatPage = () => {
      const [messageText, setMessageText] = useState("");
      const [messages, setMessages] = useState([]);
      const { socket, isConnected } = useSocket();

      useSocketListener("chatMessage", logMessage);

      function logMessage(msg) {
        setMessages((priorMessages) => [msg, ...priorMessages]);
      }

      function handleSubmit(e) {
        e.preventDefault();
        socket.emit("chatMessage", messageText);
        setMessageText("");
      }

      const messageList = messages.map((msg) => (
        <li key={msg.id}>
          <em>{msg.username}</em>: {msg.text}
        </li>
      ));
      const connectionIcon = isConnected ? "🟢" : "🔴";

      return (
        <>
          <h2>Chat {connectionIcon}</h2>
          <div>
            <form onSubmit={handleSubmit}>
              <div>
                <div>
                  <input
                    type="text"
                    value={messageText}
                    onChange={(e) => setMessageText(e.target.value)}
                  />
                </div>
                <div>
                  <button type="submit">Submit</button>
                </div>
              </div>
            </form>
            <ul>{messageList}</ul>
          </div>
        </>
      );
    };
    ```
  </TabItem>

  <TabItem value="ts" label="TypeScript">
    Wasp's **full-stack type safety** kicks in here: all the event types and payloads are automatically inferred from the server and are available on the client.

    You can additionally use the `ClientToServerPayload` and `ServerToClientPayload` helper types to get the payload type for a specific event.

    ```tsx title="src/ChatPage.tsx"
    import React, { useState } from "react";
    import {
      useSocket,
      useSocketListener,
      ClientToServerPayload,
      ServerToClientPayload,
    } from "wasp/client/webSocket";

    export const ChatPage = () => {
      const [messageText, setMessageText] = useState<
        // We are using a helper type to get the payload type for the "chatMessage" event.
        ClientToServerPayload<"chatMessage">
      >("");
      const [messages, setMessages] = useState<
        ServerToClientPayload<"chatMessage">[]
      >([]);
      // The "socket" instance is typed with the types you defined on the server.
      const { socket, isConnected } = useSocket();

      // This is a type-safe event handler: "chatMessage" event and its payload type
      // are defined on the server.
      useSocketListener("chatMessage", logMessage);

      function logMessage(msg: ServerToClientPayload<"chatMessage">) {
        setMessages((priorMessages) => [msg, ...priorMessages]);
      }

      function handleSubmit(e: React.FormEvent<HTMLFormElement>) {
        e.preventDefault();
        // This is a type-safe event emitter: "chatMessage" event and its payload type
        // are defined on the server.
        socket.emit("chatMessage", messageText);
        setMessageText("");
      }

      const messageList = messages.map((msg) => (
        <li key={msg.id}>
          <em>{msg.username}</em>: {msg.text}
        </li>
      ));
      const connectionIcon = isConnected ? "🟢" : "🔴";

      return (
        <>
          <h2>Chat {connectionIcon}</h2>
          <div>
            <form onSubmit={handleSubmit}>
              <div>
                <div>
                  <input
                    type="text"
                    value={messageText}
                    onChange={(e) => setMessageText(e.target.value)}
                  />
                </div>
                <div>
                  <button type="submit">Submit</button>
                </div>
              </div>
            </form>
            <ul>{messageList}</ul>
          </div>
        </>
      );
    };
    ```
  </TabItem>
</Tabs>

## Connecting From Outside of Your App

The Socket.IO server runs on your app's address, at Socket.IO's default `/socket.io` path. You can connect to it with your own Socket.IO client, for example from a mobile app:

```ts
import { io } from "socket.io-client"

const socket = io("https://myapp.com")
```

If you use [`client.baseDir`](../advanced/client-customization/client-config.md#base-directory), set the `path` option to the base directory followed by `/socket.io`, like `{ path: "/my-app/socket.io" }`.

If your app runs behind a reverse proxy, make sure it forwards WebSocket connections on your app's domain.

## API Reference

<CardLink
  to="../api/@wasp/spec#websocket-1"
  kind="api"
  title="WebSocket"
  description="All the options for the webSocket field of the app spec."
/>

<CardLink
  to="../api/wasp/server/webSocket#websocketdefinition"
  kind="api"
  title="WebSocketDefinition"
  description="The type of your webSocketFn function, and how to type your events."
/>

<CardLink
  to="../api/wasp/client/webSocket"
  kind="api"
  title="wasp/client/webSocket"
  description="The useSocket and useSocketListener hooks, and the payload helper types."
/>
