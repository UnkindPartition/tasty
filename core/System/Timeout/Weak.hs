-- | An abbreviated version of System.Timeout that uses weak references
module System.Timeout.Weak (timeout) where

import Control.Concurrent
import Control.Exception
  ( Exception(..)
  , handleJust
  , bracket
  , uninterruptibleMask_
  , asyncExceptionToException
  , asyncExceptionFromException
  )
import Data.Foldable (traverse_)
import Data.Unique (Unique, newUnique)
import System.Mem.Weak (deRefWeak)

newtype Timeout = Timeout Unique
  deriving Eq

instance Show Timeout where
  show _ = "<<timeout>>"

instance Exception Timeout where
  toException = asyncExceptionToException
  fromException = asyncExceptionFromException

timeout :: Int -> IO a -> IO (Maybe a)
timeout n f
  | n < 0 = fmap Just f
  | n == 0 = pure Nothing
  | otherwise = do
    pid <- myThreadId
    wpid <- mkWeakThreadId pid
    ex <- fmap Timeout newUnique
    handleJust
      (\e -> if e == ex then Just () else Nothing)
      (\_ -> pure Nothing)
      (bracket
        (forkIOWithUnmask $ \unmask -> unmask $ do
          threadDelay n
          mt <- deRefWeak wpid
          traverse_ (\t -> throwTo t ex) mt)
        (uninterruptibleMask_ . killThread)
        (\_ -> fmap Just f))
