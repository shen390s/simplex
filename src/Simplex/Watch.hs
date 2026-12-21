{-# LANGUAGE CPP #-}
{-# LANGUAGE ForeignFunctionInterface #-}

-- | Waiting for files to change, for @--watch@.  On Linux the kernel tells
-- (inotify, through the C library: no extra package is needed); elsewhere,
-- and when inotify cannot be used, 'awaitChange' just sleeps and the caller
-- looks at the modification times, as before.
module Simplex.Watch (
        Watcher, openWatcher, hasEvents, awaitChange, closeWatcher
    ) where

import Control.Concurrent (threadDelay)

#ifdef linux_HOST_OS
import Control.Concurrent (threadWaitRead)
import Control.Exception (SomeException, try)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..), CSize (..), CUInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr)
import System.Posix.Types (CSsize (..), Fd (..))
#endif

-- | Something that tells when a folder changed, or nothing (polling).
newtype Watcher = Watcher (Maybe Int)

-- | Whether the operating system reports the changes (otherwise the caller
-- has to poll).
hasEvents :: Watcher -> Bool
hasEvents (Watcher w) = maybe False (const True) w

-- | How long to wait for the writes of one save to be over, in ms.
settleTime :: Int
settleTime = 200

#ifdef linux_HOST_OS

foreign import ccall unsafe "inotify_init1" c_inotify_init1 :: CInt -> IO CInt
foreign import ccall unsafe "inotify_add_watch" c_inotify_add_watch :: CInt -> CString -> CUInt -> IO CInt
foreign import ccall unsafe "read" c_read :: CInt -> Ptr () -> CSize -> IO CSsize
foreign import ccall unsafe "close" c_close :: CInt -> IO CInt

-- IN_NONBLOCK, IN_CLOEXEC
initFlags :: CInt
initFlags = 0o4000 + 0o2000000

-- IN_CLOSE_WRITE, IN_MOVED_TO, IN_CREATE, IN_DELETE
eventMask :: CUInt
eventMask = 0x8 + 0x80 + 0x100 + 0x200

-- | Starts watching a folder (not the folders in it).
openWatcher :: FilePath -> IO Watcher
openWatcher dir = do
    r <- try $ do
        fd <- c_inotify_init1 initFlags
        if fd < 0 then return Nothing else do
            wd <- withCString dir $ \p -> c_inotify_add_watch fd p eventMask
            if wd < 0 then c_close fd >> return Nothing
                      else return (Just (fromIntegral fd))
    return $ Watcher (either (\e -> const Nothing (e :: SomeException)) id r)

-- | Reads all the events that are waiting.  Tells whether there were any.
drain :: CInt -> IO Bool
drain fd = allocaBytes 4096 $ \buf -> go buf False
    where go buf seen = do
            n <- c_read fd buf 4096
            if n > 0 then go buf True else return seen

-- | Blocks until something in the folder changed and the changes have
-- stopped for a moment.  Without events it sleeps for the given time (ms).
awaitChange :: Watcher -> Int -> IO ()
awaitChange (Watcher Nothing) ms = threadDelay (ms * 1000)
awaitChange (Watcher (Just n)) _ = do
    let fd = fromIntegral n
    threadWaitRead (Fd fd)
    settle fd
    where settle fd = do
            threadDelay (settleTime * 1000)
            more <- drain fd
            if more then settle fd else return ()

closeWatcher :: Watcher -> IO ()
closeWatcher (Watcher (Just n)) = c_close (fromIntegral n) >> return ()
closeWatcher _ = return ()

#else

openWatcher :: FilePath -> IO Watcher
openWatcher _ = return (Watcher Nothing)

awaitChange :: Watcher -> Int -> IO ()
awaitChange _ ms = threadDelay (ms * 1000)

closeWatcher :: Watcher -> IO ()
closeWatcher _ = return ()

#endif
