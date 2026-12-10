-- | The real test-suite entry point (AUDIT-38): 'Spec' itself is
-- @hspec-discover@-generated (@--no-main@, see @test\/Spec.hs@'s own
-- pragma) rather than hand-written, so this is the one place left to
-- force stdout\/stderr to UTF-8 before any spec runs — Windows'
-- legacy OEM code page (the default a plain @stack test@ inherits
-- there) can't encode an em dash or any other non-ASCII character
-- this codebase's own Haddock-derived test descriptions routinely
-- contain, and without this, hspec's own reporter crashes with
-- @commitBuffer: invalid argument@ partway through the run instead of
-- ever reporting a clean pass\/fail.
module Main (main) where

import System.IO (hSetEncoding, stderr, stdout, utf8)
import Test.Hspec (hspec)

import qualified Spec

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  hspec Spec.spec
