{-# LANGUAGE CPP #-}
{-# LANGUAGE ForeignFunctionInterface #-}

-- | Waiting for files to change, for @--watch@.  On Linux the kernel tells
-- (inotify, through the C library: no extra package is needed), and so it does
-- on macOS and the BSDs (kqueue, with a little C in @cbits/kqueue.c@);
-- elsewhere, and when the events cannot be used, 'awaitChange' just sleeps
-- and the caller looks at the modification times, as before.
module Simplex.Watch (
        Watcher, openWatcher, hasEvents, awaitChange, closeWatcher
    ) where

import Control.Concurrent (threadDelay)

#if defined(linux_HOST_OS)
import Control.Concurrent (threadWaitRead)
import Control.Exception (SomeException, try)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..), CSize (..), CUInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr)
import System.Posix.Types (CSsize (..), Fd (..))
#elif defined(darwin_HOST_OS) || defined(freebsd_HOST_OS) || defined(netbsd_HOST_OS) \
    || defined(openbsd_HOST_OS) || defined(dragonfly_HOST_OS)
#define SIMPLEX_KQUEUE 1
import Control.Concurrent (threadWaitRead)
import Control.Exception (IOException, SomeException, try)
import Control.Monad (filterM, forM, unless)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..))
import System.Directory (doesFileExist, getDirectoryContents)
import System.FilePath ((</>))
import System.Posix.Types (Fd (..))
#endif

-- | How long to wait for the writes of one save to be over, in ms (used where
-- the system reports events).
#if defined(linux_HOST_OS) || defined(darwin_HOST_OS) || defined(freebsd_HOST_OS) || defined(netbsd_HOST_OS) \
    || defined(openbsd_HOST_OS) || defined(dragonfly_HOST_OS)
settleTime :: Int
settleTime = 200
#endif

#if defined(linux_HOST_OS)

-- | Something that tells when a folder changed, or nothing (polling).
newtype Watcher = Watcher (Maybe Int)

-- | Whether the operating system reports the changes (otherwise the caller
-- has to poll).
hasEvents :: Watcher -> Bool
hasEvents (Watcher w) = maybe False (const True) w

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

#elif defined(SIMPLEX_KQUEUE)

-- kqueue tells about the files that are open, not about a folder as a whole:
-- the folder itself tells when a file comes, goes or is renamed, and each
-- file in it tells when it is written to.  So the watcher keeps a descriptor
-- for the folder and one for each file, and opens them again after each
-- change (a file that was replaced by a rename is another file then).

data Queue = Queue {
        qFd    :: CInt
    ,   qDir   :: FilePath
    ,   qWatch :: IORef [CInt]
        -- ^ the descriptors of the folder and its files
    }

-- | Something that tells when a folder changed, or nothing (polling).
newtype Watcher = Watcher (Maybe Queue)

-- | Whether the operating system reports the changes (otherwise the caller
-- has to poll).
hasEvents :: Watcher -> Bool
hasEvents (Watcher w) = maybe False (const True) w

foreign import ccall unsafe "simplex_kqueue" c_kqueue :: IO CInt
foreign import ccall unsafe "simplex_kq_watch" c_kq_watch :: CInt -> CString -> IO CInt
foreign import ccall unsafe "simplex_kq_drain" c_kq_drain :: CInt -> IO CInt
foreign import ccall unsafe "close" c_close :: CInt -> IO CInt

-- | The most files that are watched; a folder with more is not watched file
-- by file (a change in a file that is not watched is seen when another one
-- is).
maxFiles :: Int
maxFiles = 400

-- | Starts watching a folder (not the folders in it).
openWatcher :: FilePath -> IO Watcher
openWatcher dir = do
    r <- try $ do
        kq <- c_kqueue
        if kq < 0 then return Nothing else do
            ref <- newIORef []
            let q = Queue kq dir ref
            ok <- watchAll q
            if ok then return (Just q) else c_close kq >> return Nothing
    return $ Watcher (either (\e -> const Nothing (e :: SomeException)) id r)

-- | Drops the descriptors that are open, then opens the folder and the files
-- in it.  Tells whether the folder could be watched.
watchAll :: Queue -> IO Bool
watchAll q = do
    old <- readIORef (qWatch q)
    mapM_ c_close old
    writeIORef (qWatch q) []
    names <- fmap (either (const []) id)
                 (try (getDirectoryContents (qDir q)) :: IO (Either IOException [FilePath]))
    files <- filterM doesFileExist [ qDir q </> n | n <- take maxFiles names, n /= ".", n /= ".." ]
    fds <- forM (qDir q : files) $ \p -> withCString p (c_kq_watch (qFd q))
    let good = filter (>= 0) fds
    writeIORef (qWatch q) good
    return (take 1 fds /= [-1])

-- | Blocks until something in the folder changed and the changes have
-- stopped for a moment.  Without events it sleeps for the given time (ms).
awaitChange :: Watcher -> Int -> IO ()
awaitChange (Watcher Nothing) ms = threadDelay (ms * 1000)
awaitChange (Watcher (Just q)) _ = do
    -- a kqueue can be waited for like a file: it can be read while it holds events
    threadWaitRead (Fd (qFd q))
    settle
    _ <- watchAll q
    return ()
    where settle = do
            threadDelay (settleTime * 1000)
            n <- c_kq_drain (qFd q)
            unless (n <= 0) settle

closeWatcher :: Watcher -> IO ()
closeWatcher (Watcher (Just q)) = do
    old <- readIORef (qWatch q)
    mapM_ c_close old
    writeIORef (qWatch q) []
    _ <- c_close (qFd q)
    return ()
closeWatcher _ = return ()

#else

-- | Something that tells when a folder changed, or nothing (polling).
newtype Watcher = Watcher (Maybe Int)

hasEvents :: Watcher -> Bool
hasEvents _ = False

openWatcher :: FilePath -> IO Watcher
openWatcher _ = return (Watcher Nothing)

awaitChange :: Watcher -> Int -> IO ()
awaitChange _ ms = threadDelay (ms * 1000)

closeWatcher :: Watcher -> IO ()
closeWatcher _ = return ()

#endif
