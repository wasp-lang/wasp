{{={= =}=}}
# syntax=docker/dockerfile:1
# NOTE: Why do we specify alpine version here?
#   Because if not, we had situations where it would use the different version
#   locally and on Github CI. This way we ensure exact version is used,
#   and also have control over updating it (instead of update surprising us).
FROM node:{= nodeVersion =}-alpine3.24 AS node


# We split Dockerfile into base, server-builder and server-production.
# This way we have separate situations -> in server-builder we build all
# we need to run the server, and then in server-production we start fresh
# and just copy what we need from server-builder, avoiding intermediate
# artifacts and any settings / pollution we don't need in production
# but only for building.
#
# Docker reuses a layer only while every file copied before it is unchanged,
# so each stage copies files in the order they change least to most often.
# A code change then rebuilds only the steps that depend on the code.


FROM node AS base
RUN apk --no-cache -U upgrade # To ensure any potential security patches are applied.


# Todo: The 'server-builder' image stays on disk under <none>:<none> and is
# relatively large (~900 MB), should we remove it? Or is it useful for future
# builds?
FROM base AS server-builder
# Building the Docker image on Apple's Silicon Mac fails without python3 (the build
# throws `node-gyp` errors when it tries to compile native deps. Installing
# `python3` fixes the issue.
RUN apk add --no-cache python3 build-base libtool autoconf automake
WORKDIR /app
COPY --link package.json package-lock.json ./
COPY --link server/package.json .wasp/out/server/
COPY --link sdk/wasp/package.json .wasp/out/sdk/wasp/
COPY --link libs .wasp/out/libs
# Install scripts can read project files, so the full install runs again below,
# once the code is in place. This first install fills npm's cache, so the
# second one doesn't download the packages again.
RUN npm ci --ignore-scripts
{=# usingPrisma =}
COPY --link db/schema.prisma .wasp/out/db/
{=/ usingPrisma =}
# We mirror the same directory structure as the Wasp project.
COPY --link tsconfig*.json *.config.* ./
COPY --link types .wasp/out/types
COPY --link sdk .wasp/out/sdk
COPY --link server .wasp/out/server
COPY --link public ./public
COPY --link src ./src
RUN npm ci
{=# usingPrisma =}
RUN npx prisma generate --schema='{= dbSchemaFile =}'
{=/ usingPrisma =}
# The client's env vars end up in the files that browsers download, so the app
# needs them when it's built. The argument has the format of a `.env` file.
ARG {= clientEnvBuildArgName =}=""
# Building the app should come after Prisma generation.
#
# The build puts the dependencies next to the server. We move them out so they
# can have their own layer in the next stage.
RUN npx vite build \
  && mkdir -p {= builtServerDir =}node_modules \
  && mv {= builtServerDir =}node_modules /app/production_node_modules


# TODO: Use pm2?
# TODO: Use non-root user (node).
FROM base AS server-production
ENV NODE_ENV=production
# How many seconds the server waits for the requests and jobs in progress when
# it stops. Hosts usually give containers more time than that if you ask them.
ENV SERVER_SHUTDOWN_TIMEOUT={= shutdownTimeoutSeconds =}
WORKDIR /app
# The dependencies already have every package the server needs, so this stage
# needs no `npm install`. They have their own layer, so a code change only ships
# the small layer with the built app.
COPY --link --from=server-builder /app/production_node_modules {= builtServerDir =}node_modules
COPY --link server/startProduction.mts .wasp/out/server/
COPY --link db/ .wasp/out/db/
COPY --link --from=server-builder /app/{= builtAppDir =} {= builtAppDir =}
# Runs Node.js directly because npm doesn't pass on the signals that stop the
# container.
ENTRYPOINT ["node", ".wasp/out/server/startProduction.mts"]


# Any user-defined Dockerfile contents will be appended below.
{=& userDockerfile =}
