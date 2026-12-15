module Util.Prisma where

import Data.Either (fromRight)
import Data.Text qualified as T
import Wasp.Psl.Ast.Model qualified as Psl.Model
import Wasp.Psl.Ast.Schema qualified as Psl.Schema
import Wasp.Psl.Parser.Model qualified as Psl.Model.Parser
import Wasp.Psl.Parser.Schema qualified as Psl.Schema.Parser

getPrismaSchema :: T.Text -> Psl.Schema.Schema
getPrismaSchema = fromRight (error "Failed to parse Prisma schema") . Psl.Schema.Parser.parsePrismaSchema . T.unpack

getPrismaModelBody :: T.Text -> Psl.Model.Body
getPrismaModelBody = fromRight (error "Failed to parse Prisma model body") . Psl.Model.Parser.parseBody . T.unpack
