module MockIO.RenderDoMock
  ( renderWithDoMock )
where

-- base --------------------------------

import Data.Function  ( ($) )

-- base-unicode-symbols ----------------

import Data.Eq.Unicode        ( (≡) )
import Data.Function.Unicode  ( (∘) )

-- log-plus ----------------------------

import LogPlus.LogEntry       ( attrs )
import LogPlus.LogRenderOpts  ( LogR )

-- more-unicode ------------------------

import Data.MoreUnicode.Lens  ( (⊣) )

-- prettyprinter -----------------------

import Prettyprinter  ( annotate )

-- prettyprinter-ansi-terminal ---------

import Prettyprinter.Render.Terminal  ( italicized )

------------------------------------------------------------
--                     local imports                      --
------------------------------------------------------------

import MockIO.DoMock        ( DoMock( DoMock ), HasDoMock( doMock ) )

--------------------------------------------------------------------------------

renderWithDoMock ∷ HasDoMock τ ⇒ LogR τ

renderWithDoMock f m = if m ⊣ attrs ∘ doMock ≡ DoMock
                       then annotate italicized $ f m
                       else f m

-- that's all, folks! ----------------------------------------------------------
