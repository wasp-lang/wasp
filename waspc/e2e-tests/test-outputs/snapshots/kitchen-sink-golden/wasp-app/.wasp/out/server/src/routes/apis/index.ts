import express from 'express'
import { prisma } from 'wasp/server'
import { defineHandler } from 'wasp/server/utils'
import { type MiddlewareConfigFn, globalMiddlewareConfigForExpress } from '../../middleware/index.js'
import auth from 'wasp/server/core/auth'
import { type AuthUserData, makeAuthUserIfPossible } from 'wasp/auth/user'

import { barNamespaceMiddlewareFn as _waspbarNamespaceMiddlewareFnnamespaceMiddlewareConfigFn } from "../../../../../../src/features/apis/apis"
import { defaultMiddlewareForStreamingText as _waspdefaultMiddlewareForStreamingTextnamespaceMiddlewareConfigFn } from "../../../../../../src/features/streaming/api"

import { fooBar as _waspfooBarfn } from "../../../../../../src/features/apis/apis"
import { fooBarMiddlewareFn as _waspfooBarmiddlewareConfigFn } from "../../../../../../src/features/apis/apis"
import { headBarBaz as _waspheadBarBazfn } from "../../../../../../src/features/apis/apis"
import { barBaz as _waspbarBazfn } from "../../../../../../src/features/apis/apis"
import { patchBarBaz as _wasppatchBarBazfn } from "../../../../../../src/features/apis/apis"
import { webhookCallback as _waspwebhookCallbackfn } from "../../../../../../src/features/apis/apis"
import { webhookCallbackMiddlewareFn as _waspwebhookCallbackmiddlewareConfigFn } from "../../../../../../src/features/apis/apis"
import { throwPlainError as _waspthrowPlainErrorfn } from "../../../../../../src/features/errors/apis"
import { throwExpectedHttpError as _waspthrowExpectedHttpErrorfn } from "../../../../../../src/features/errors/apis"
import { throwUnexpectedHttpError as _waspthrowUnexpectedHttpErrorfn } from "../../../../../../src/features/errors/apis"
import { throwErrorAfterResponseStarted as _waspthrowErrorAfterResponseStartedfn } from "../../../../../../src/features/errors/apis"
import { getReportedServerErrors as _waspgetReportedServerErrorsfn } from "../../../../../../src/features/errors/serverOnError"
import { streamingText as _waspstreamingTextfn } from "../../../../../../src/features/streaming/api"

const idFn: MiddlewareConfigFn = x => x

const _waspheadBarBazmiddlewareConfigFn = idFn
const _waspbarBazmiddlewareConfigFn = idFn
const _wasppatchBarBazmiddlewareConfigFn = idFn
const _waspthrowPlainErrormiddlewareConfigFn = idFn
const _waspthrowExpectedHttpErrormiddlewareConfigFn = idFn
const _waspthrowUnexpectedHttpErrormiddlewareConfigFn = idFn
const _waspthrowErrorAfterResponseStartedmiddlewareConfigFn = idFn
const _waspgetReportedServerErrorsmiddlewareConfigFn = idFn
const _waspstreamingTextmiddlewareConfigFn = idFn

const router = express.Router()

router.use("/bar", globalMiddlewareConfigForExpress(_waspbarNamespaceMiddlewareFnnamespaceMiddlewareConfigFn))
router.use("/api/streaming-test", globalMiddlewareConfigForExpress(_waspdefaultMiddlewareForStreamingTextnamespaceMiddlewareConfigFn))

const fooBarMiddleware = globalMiddlewareConfigForExpress(_waspfooBarmiddlewareConfigFn)
router.all(
  "/foo/bar",
  [auth, ...fooBarMiddleware],
  defineHandler(
    (
      req: Parameters<typeof _waspfooBarfn>[0] & { user: AuthUserData | null },
      res: Parameters<typeof _waspfooBarfn>[1],
    ) => {
      const context = {
        user: makeAuthUserIfPossible(req.user),
        entities: {
          Task: prisma.task,
        },
      }
      return _waspfooBarfn(req, res, context)
    }
  )
)
const headBarBazMiddleware = globalMiddlewareConfigForExpress(_waspheadBarBazmiddlewareConfigFn)
router.head(
  "/bar/baz",
  headBarBazMiddleware,
  defineHandler(
    (
      req: Parameters<typeof _waspheadBarBazfn>[0],
      res: Parameters<typeof _waspheadBarBazfn>[1],
    ) => {
      const context = {
        entities: {
        },
      }
      return _waspheadBarBazfn(req, res, context)
    }
  )
)
const barBazMiddleware = globalMiddlewareConfigForExpress(_waspbarBazmiddlewareConfigFn)
router.get(
  "/bar/baz",
  barBazMiddleware,
  defineHandler(
    (
      req: Parameters<typeof _waspbarBazfn>[0],
      res: Parameters<typeof _waspbarBazfn>[1],
    ) => {
      const context = {
        entities: {
          Task: prisma.task,
        },
      }
      return _waspbarBazfn(req, res, context)
    }
  )
)
const patchBarBazMiddleware = globalMiddlewareConfigForExpress(_wasppatchBarBazmiddlewareConfigFn)
router.patch(
  "/bar/baz",
  patchBarBazMiddleware,
  defineHandler(
    (
      req: Parameters<typeof _wasppatchBarBazfn>[0],
      res: Parameters<typeof _wasppatchBarBazfn>[1],
    ) => {
      const context = {
        entities: {
        },
      }
      return _wasppatchBarBazfn(req, res, context)
    }
  )
)
const webhookCallbackMiddleware = globalMiddlewareConfigForExpress(_waspwebhookCallbackmiddlewareConfigFn)
router.post(
  "/webhook/callback",
  webhookCallbackMiddleware,
  defineHandler(
    (
      req: Parameters<typeof _waspwebhookCallbackfn>[0],
      res: Parameters<typeof _waspwebhookCallbackfn>[1],
    ) => {
      const context = {
        entities: {
        },
      }
      return _waspwebhookCallbackfn(req, res, context)
    }
  )
)
const throwPlainErrorMiddleware = globalMiddlewareConfigForExpress(_waspthrowPlainErrormiddlewareConfigFn)
router.get(
  "/errors/plain",
  throwPlainErrorMiddleware,
  defineHandler(
    (
      req: Parameters<typeof _waspthrowPlainErrorfn>[0],
      res: Parameters<typeof _waspthrowPlainErrorfn>[1],
    ) => {
      const context = {
        entities: {
        },
      }
      return _waspthrowPlainErrorfn(req, res, context)
    }
  )
)
const throwExpectedHttpErrorMiddleware = globalMiddlewareConfigForExpress(_waspthrowExpectedHttpErrormiddlewareConfigFn)
router.get(
  "/errors/expected-http",
  throwExpectedHttpErrorMiddleware,
  defineHandler(
    (
      req: Parameters<typeof _waspthrowExpectedHttpErrorfn>[0],
      res: Parameters<typeof _waspthrowExpectedHttpErrorfn>[1],
    ) => {
      const context = {
        entities: {
        },
      }
      return _waspthrowExpectedHttpErrorfn(req, res, context)
    }
  )
)
const throwUnexpectedHttpErrorMiddleware = globalMiddlewareConfigForExpress(_waspthrowUnexpectedHttpErrormiddlewareConfigFn)
router.get(
  "/errors/unexpected-http",
  throwUnexpectedHttpErrorMiddleware,
  defineHandler(
    (
      req: Parameters<typeof _waspthrowUnexpectedHttpErrorfn>[0],
      res: Parameters<typeof _waspthrowUnexpectedHttpErrorfn>[1],
    ) => {
      const context = {
        entities: {
        },
      }
      return _waspthrowUnexpectedHttpErrorfn(req, res, context)
    }
  )
)
const throwErrorAfterResponseStartedMiddleware = globalMiddlewareConfigForExpress(_waspthrowErrorAfterResponseStartedmiddlewareConfigFn)
router.get(
  "/errors/after-response-started",
  throwErrorAfterResponseStartedMiddleware,
  defineHandler(
    (
      req: Parameters<typeof _waspthrowErrorAfterResponseStartedfn>[0],
      res: Parameters<typeof _waspthrowErrorAfterResponseStartedfn>[1],
    ) => {
      const context = {
        entities: {
        },
      }
      return _waspthrowErrorAfterResponseStartedfn(req, res, context)
    }
  )
)
const getReportedServerErrorsMiddleware = globalMiddlewareConfigForExpress(_waspgetReportedServerErrorsmiddlewareConfigFn)
router.get(
  "/errors/reported",
  getReportedServerErrorsMiddleware,
  defineHandler(
    (
      req: Parameters<typeof _waspgetReportedServerErrorsfn>[0],
      res: Parameters<typeof _waspgetReportedServerErrorsfn>[1],
    ) => {
      const context = {
        entities: {
        },
      }
      return _waspgetReportedServerErrorsfn(req, res, context)
    }
  )
)
const streamingTextMiddleware = globalMiddlewareConfigForExpress(_waspstreamingTextmiddlewareConfigFn)
router.get(
  "/api/streaming-test",
  [auth, ...streamingTextMiddleware],
  defineHandler(
    (
      req: Parameters<typeof _waspstreamingTextfn>[0] & { user: AuthUserData | null },
      res: Parameters<typeof _waspstreamingTextfn>[1],
    ) => {
      const context = {
        user: makeAuthUserIfPossible(req.user),
        entities: {
        },
      }
      return _waspstreamingTextfn(req, res, context)
    }
  )
)

export default router
