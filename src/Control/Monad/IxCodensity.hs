{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Control.Monad.IxCodensity where

import Control.Comonad.Indexed
import Control.Monad.Indexed
import Control.Monad.Indexed.Free
import Relude

newtype IxCodensity m i j a = IxCodensity
  {runIxCodensity :: forall k r. (a -> m j k r) -> m i k r}

instance IxFunctor (IxCodensity m) where
  imap f (IxCodensity g) = IxCodensity $ \cont -> g (cont . f)

instance IxPointed (IxCodensity m) where ireturn a = IxCodensity ($ a)

instance IxApplicative (IxCodensity m) where
  iap (IxCodensity f) (IxCodensity g) = IxCodensity $ \cont -> f (\h -> g (cont . h))

instance IxMonad (IxCodensity m) where
  ibind g (IxCodensity f) = IxCodensity $ \cont -> f (\a -> runIxCodensity (g a) cont)

instance Functor (IxCodensity m i j) where
  fmap f (IxCodensity g) = IxCodensity $ \cont -> g (cont . f)

instance Applicative (IxCodensity m i i) where
  pure a = IxCodensity ($ a)
  IxCodensity f <*> IxCodensity g = IxCodensity $ \cont -> f (\h -> g (cont . h))

instance Monad (IxCodensity m i i) where
  IxCodensity f >>= g = IxCodensity $ \cont -> f (\a -> runIxCodensity (g a) cont)

lowerIxCodensity :: (IxMonad m) => IxCodensity m i j a -> m i j a
lowerIxCodensity (IxCodensity f) = f ireturn
{-# INLINE lowerIxCodensity #-}

type ImprovedIxFree m = IxCodensity (IxFree m)

liftImprovedIxFree ::
  (IxMonadFree m (IxFree m), IxFunctor m) => m i j a -> ImprovedIxFree m i j a
liftImprovedIxFree action = IxCodensity $ \cont -> iliftFree action >>>= cont
{-# INLINE liftImprovedIxFree #-}
