{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

{- HLINT ignore "Eta reduce" -}

-- |
-- For basic type-level integrations, the provided 'KnownMemoryLayout'
-- class is sufficient. This package exists for when it isn't, and you need full (fake)
-- dependent typing via singletons.
--
-- In a strongly typed GPU eDSL, the point at which you want this module  may arrive
-- sooner than you'd think.
--
-- All instances here are presently handwritten and inlined where appropriate.
--
-- == Conversions
--
-- If you need 'SingI' but have 'KnownMemoryLayout':
--
-- @
-- withSingI (memoryLayoutSing @layout) f
-- @
module Foreign.GPU.Storable.Aligned.Singletons () where

import Data.Singletons (Sing, SingI (..), SingKind (..), SomeSing (..))
import Data.Singletons.Decide (
  Decision (..),
  SDecide (..),
  decideEquality,
  type (:~:) (Refl),
 )
import Data.Type.Coercion (TestCoercion (..), repr)
import Data.Type.Equality (TestEquality (..))
import Foreign.GPU.Storable.Aligned (MemoryLayout (..), SMemoryLayout (..))
import Prelude ((<$>))

type instance Sing = SMemoryLayout

instance SingI Std140 where
  sing = SStd140
  {-# INLINE sing #-}

instance SingI Std430 where
  sing = SStd430
  {-# INLINE sing #-}

instance SingI Scalar where
  sing = SScalar
  {-# INLINE sing #-}

instance SingKind MemoryLayout where
  type Demote MemoryLayout = MemoryLayout
  fromSing = \case
    SStd140 -> Std140
    SStd430 -> Std430
    SScalar -> Scalar
  toSing = \case
    Std140 -> SomeSing SStd140
    Std430 -> SomeSing SStd430
    Scalar -> SomeSing SScalar
  {-# INLINE fromSing #-}
  {-# INLINE toSing #-}

instance SDecide MemoryLayout where
  a %~ b = case (a, b) of
    (SStd140, SStd140) -> Proved Refl
    (SStd430, SStd430) -> Proved Refl
    (SScalar, SScalar) -> Proved Refl
    _ -> Disproved \case {}
  {-# INLINE (%~) #-}

instance TestEquality SMemoryLayout where
  testEquality a b = decideEquality a b
  {-# INLINE testEquality #-}

instance TestCoercion SMemoryLayout where
  testCoercion a b = repr <$> testEquality a b
  {-# INLINE testCoercion #-}
