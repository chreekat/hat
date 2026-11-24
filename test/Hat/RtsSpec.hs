module Hat.RtsSpec (spec) where

import Foreign.Ptr (Ptr)
import Test.Hspec

-- | What the String literals of this binary are linked to enter.
foreign import ccall "&stg_unpack_cstring_info" literalEntry :: Ptr ()
foreign import ccall "&stg_unpack_cstring_utf8_info" utf8LiteralEntry :: Ptr ()

-- | The entry code of @cbits/unpack_cstring.cmm@.
foreign import ccall "&__wrap_stg_unpack_cstring_info" ownEntry :: Ptr ()
foreign import ccall "&__wrap_stg_unpack_cstring_utf8_info" ownUtf8Entry :: Ptr ()

spec :: Spec
spec = describe "a String literal" $
    -- GHC #27272.
    it "is entered through hat's entry code, not the runtime's" $ do
        literalEntry `shouldBe` ownEntry
        utf8LiteralEntry `shouldBe` ownUtf8Entry
