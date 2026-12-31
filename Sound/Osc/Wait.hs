-- | Waiting (for replies).
module Sound.Osc.Wait where

{- | Repeat action while predicate /f/ is 'False' when applied to result.

>>> import Data.IORef
>>> n <- newIORef (0 :: Int)
>>> whileFalse (>= 3) (modifyIORef n (+ 1) >> readIORef n) >>= print
3
-}
whileFalse :: Monad m => (a -> Bool) -> m a -> m a
whileFalse f = whileTrue (not . f)

-- | Repeat action while predicate /f/ is 'True' when applied to result.
whileTrue :: Monad m => (a -> Bool) -> m a -> m a
whileTrue f act =
  let g p = if f p then recur else return p
      recur = act >>= g
  in recur

-- | Repeat action while /f/ is 'Nothing' when applied to result.
whileNothing :: Monad m => (a -> Maybe b) -> m a -> m b
whileNothing f act =
  let g p = maybe recur return (f p)
      recur = act >>= g
  in recur
