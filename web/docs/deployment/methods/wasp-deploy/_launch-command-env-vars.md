<!--  Use for both Railway and Fly intro sections in the cli.md --->
When you run the `launch` command, Wasp CLI sets the environment variables that every Wasp app needs:

1. `WASP_WEB_CLIENT_URL` and `WASP_SERVER_URL`, both with the address of your app.
2. `DATABASE_URL`, which your app needs to connect to the database.
3. `JWT_SECRET`, which is required for authentication to work.
4. `MCP_SECRET` which is required if your app has an MCP server.
5. `PORT` which tells your server app where to listen for requests.
