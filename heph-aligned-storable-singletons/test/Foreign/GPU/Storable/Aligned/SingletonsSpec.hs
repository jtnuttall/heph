module Foreign.GPU.Storable.Aligned.SingletonsSpec where

import Data.Foldable
import Data.Singletons
import Foreign.GPU.Storable.Aligned (MemoryLayout (..))
import Test.Tasty.HUnit

import Foreign.GPU.Storable.Aligned.Singletons ()

-- Test needs are pretty light. GHC 9.10+ enforces totality on SDecide through
-- -Werror, so the remaining gap has to do with existentialization via SomeSing.

unit_fromSing_matches_SingI :: Assertion
unit_fromSing_matches_SingI = do
  fromSing (sing @Std140) @=? Std140
  fromSing (sing @Std430) @=? Std430
  fromSing (sing @Scalar) @=? Scalar

allLayouts :: [MemoryLayout]
allLayouts = [minBound .. maxBound]

unit_SingKind_round_trips :: Assertion
unit_SingKind_round_trips = for_ allLayouts \layout ->
  withSomeSing layout \sactual ->
    fromSing sactual @=? layout
