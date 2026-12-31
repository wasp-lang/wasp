module Wasp.Cli.Console
  ( Console (..),
    newConsoleViaShell,
    PromptInputEnded (..),
  )
where

import Control.Monad.Catch (MonadMask, bracket_)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Wasp.Cli.Console.Internal.TerminalPrompter (makeTerminalPrompter)
import Wasp.Cli.Console.Internal.TerminalReporter (makeLineByLineReporter, makeLiveLineReporter)
import Wasp.Cli.Console.Prompter (Prompter)
import Wasp.Cli.Shell (PromptInputEnded (..), Shell)
import Wasp.Cli.Shell qualified as Shell
import Wasp.Reporter (Reporter (..))
import Wasp.Util.IO.Process (OutputStream, WriteOutput)

-- | Everything the CLI uses to talk to the user.
data Console = Console
  { reporter :: Reporter,
    writeRawOutput :: WriteOutput,
    -- | Missing when there is nobody to answer the questions. The code that
    -- wants to ask one decides what to do then.
    prompter :: Maybe Prompter,
    -- | Whether Wasp's messages end up in a terminal. 'Nothing' means that Wasp
    -- couldn't tell.
    isMessageOutputATerminal :: Maybe Bool,
    -- | Runs an action that writes to the terminal or reads from it on its
    -- own, e.g. a tool that asks the user questions. Wasp keeps its own
    -- changing parts (like a spinner) off the screen until the action ends.
    --
    -- Record dot syntax doesn't work on this field, so call it as
    -- @handOverTerminal console@.
    handOverTerminal :: forall m a. (MonadIO m, MonadMask m) => m a -> m a
  }

newConsoleViaShell :: Shell -> OutputStream -> Console
newConsoleViaShell shell messageStream =
  Console
    { reporter = maybe (makeLineByLineReporter shell messageStream) makeLiveLineReporter $ Shell.getLiveTerminal shell messageStream,
      writeRawOutput = Shell.write shell,
      prompter = makeTerminalPrompter <$> Shell.getInteractiveTerminal shell messageStream,
      isMessageOutputATerminal = Shell.isTerminal shell messageStream,
      handOverTerminal = case Shell.getLiveTerminal shell messageStream of
        Just terminal -> bracket_ (liftIO $ Shell.suspendLiveLine terminal) (liftIO $ Shell.resumeLiveLine terminal)
        Nothing -> id
    }
