-- | The only module that works with stdout, stdin and stderr. Everything Wasp
-- writes to them or reads from them goes through here.
--
-- It also knows what each of them can do (e.g. whether an output shows text
-- styles) and behaves accordingly, so that no other module has to check.
--
-- A lint rule in @.hlint.yaml@ keeps the other modules away from the three
-- handles and from the functions that use them without naming them (e.g.
-- 'putStrLn'). See https://github.com/wasp-lang/wasp/issues/5493 for details.
module Wasp.Cli.Shell
  ( Shell,
    newStdShell,
    newShellWith,
    writeLine,
    write,
    isTerminal,
    InteractiveTerminal,
    getInteractiveTerminal,
    displayLine,
    ask,
    LiveTerminal,
    getLiveTerminal,
    writeLineAboveLiveLine,
    showLiveLine,
    hideLiveLine,
    suspendLiveLine,
    resumeLiveLine,
    PromptInputEnded (..),
  )
where

import Wasp.Cli.Shell.Internal
