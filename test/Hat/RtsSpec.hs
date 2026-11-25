module Hat.RtsSpec (spec) where

import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import Test.Hspec

-- | What the String literals of this binary are linked to enter.
foreign import ccall "&stg_unpack_cstring_info" literalEntry :: Ptr ()
foreign import ccall "&stg_unpack_cstring_utf8_info" utf8LiteralEntry :: Ptr ()

-- | The entry code of @cbits/unpack_cstring.cmm@.
foreign import ccall "&__wrap_stg_unpack_cstring_info" ownEntry :: Ptr ()
foreign import ccall "&__wrap_stg_unpack_cstring_utf8_info" ownUtf8Entry :: Ptr ()

-- Note [String literals of other packages]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The closures of two String literals compiled into other packages: the
-- words of an error in base's "Control.Concurrent.QSem" and of one in
-- text's "Data.Text.Internal". A literal's closure holds its entry code
-- until the literal is first read, so these are ones nothing in the suite
-- reads.
--
-- GHC numbers such closures itself, and a boot package's symbols carry its
-- build's id: a compiler that names them otherwise fails this module's
-- link. Any other closure that starts with the literals' entry code will
-- do then; among the binary's symbols ending in @_closure@ they are the
-- ones whose first word is the address of a symbol above. A package that
-- does not come with the compiler has an id that changes with the build
-- plan, so none of its closures can be named here; it is linked as text
-- is.
foreign import ccall "&base_ControlziConcurrentziQSem_newQSem2_closure"
    baseLiteral :: Ptr (Ptr ())
foreign import ccall "&textzm2zi1zi3zmcc24_DataziTextziInternal_mul10_closure"
    textLiteral :: Ptr (Ptr ())

spec :: Spec
spec = describe "a String literal" $ do
    -- GHC #27272.
    it "is entered through hat's entry code, not the runtime's" $ do
        literalEntry `shouldBe` ownEntry
        utf8LiteralEntry `shouldBe` ownUtf8Entry

    -- A link that leaves other packages their own reference to the
    -- runtime's entry code, as a dynamic one does, fails this.
    -- See Note [String literals of other packages]
    it "is entered through hat's entry code where another package holds it" $ do
        peek baseLiteral `shouldReturn` ownEntry
        peek textLiteral `shouldReturn` ownEntry
