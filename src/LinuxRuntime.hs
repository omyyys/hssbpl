{-# LANGUAGE ForeignFunctionInterface #-}
module LinuxRuntime (runGuest) where

import Interpreter
import qualified GuestMemory as M
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import qualified Data.Set as Set
import Foreign
import Foreign.C
import System.Exit (ExitCode(..))
import System.IO (hFlush, hPutStrLn, stderr, stdout)
import System.IO.Error (tryIOError)
import System.Posix.Process (ProcessStatus(..), exitImmediately, forkProcess, getProcessStatus)

foreign import ccall safe "read" cRead :: CInt -> Ptr Word8 -> CSize -> IO CLong
foreign import ccall safe "write" cWrite :: CInt -> CString -> CSize -> IO CLong
foreign import ccall safe "openat" cOpen :: CInt -> CString -> CInt -> CUInt -> IO CInt
foreign import ccall safe "close" cClose :: CInt -> IO CInt
foreign import ccall safe "time" cTime :: Ptr Int64 -> IO Int64
foreign import ccall safe "nanosleep" cSleep :: Ptr Int64 -> Ptr Int64 -> IO CInt
foreign import ccall safe "wait4" cWait :: CInt -> Ptr CInt -> CInt -> Ptr Word8 -> IO CInt
foreign import ccall unsafe "execve" cExec :: CString -> Ptr CString -> Ptr CString -> IO CInt

status :: Int64 -> ExitCode
status n = case fromIntegral (n .&. 255) of
    0 -> ExitSuccess
    code -> ExitFailure code

result :: Integral a => IO a -> IO Int64
result action = do
    n <- action
    if n /= -1 then return (fromIntegral n) else do
        Errno e <- getErrno
        return (negate (fromIntegral e))

-- Only the worker can replace its image or close guest descriptors.
runGuest :: Evaluation ExecutionResult -> IO ExitCode
runGuest action = do
    hFlush stdout
    pid <- forkProcess (drive (Set.fromList [0,1,2]) action)
    outcome <- getProcessStatus True False pid
    case outcome of
        Just (Exited code) -> return code
        Just (Terminated sig _) -> return (ExitFailure (128 + fromIntegral sig))
        _ -> return (ExitFailure 1)

type Descriptors = Set.Set Int64

drive :: Descriptors -> Evaluation ExecutionResult -> IO ()
drive _ (Done _) = exitImmediately ExitSuccess
drive _ (Failed err) = do
    hPutStrLn stderr (show err)
    hFlush stderr
    exitImmediately (ExitFailure 1)
drive fds (Ask (Print bs mem) resume) = do
    if Set.member 1 fds then writeAll bs else return ()
    drive fds (resume (0,mem))
drive fds (Ask (Syscall n args mem) resume) = case (n,args) of
    (0,[fd,p,k]) -> transfer fd p k True
    (1,[fd,p,k]) -> transfer fd p k False
    (2,[p,flags,mode]) -> open (-100) p flags mode
    (257,[dir,p,flags,mode]) -> open dir p flags mode
    (3,[fd]) | Set.member fd fds -> do
        rc <- result (cClose (fromIntegral fd))
        drive (Set.delete fd fds) (resume (rc,mem))
    (3,[_]) -> reply (-9)
    (12,[p]) -> drive fds (resume (M.changeBreak p mem))
    (35,[req,remPtr]) -> case (M.load mem req 8, M.load mem (req+8) 8) of
        (Just sec,Just ns) | M.valid mem req 16 -> do
            (rc,remaining) <- withArray [sec,ns] $ \input -> allocaArray 2 $ \rest -> do
                r <- result (cSleep input rest)
                bs <- if r == -4 && remPtr /= 0
                      then B.packCStringLen (castPtr rest,16) else return B.empty
                return (r,bs)
            respond rc (M.putBytes mem remPtr remaining)
        _ -> reply (-14)
    (57,[]) -> do
        child <- tryIOError (forkProcess (drive fds (resume (0,mem))))
        reply (either (const (-11)) fromIntegral child)
    (59,[path,av,ev]) -> case (M.cString mem path,M.strings mem av,M.strings mem ev) of
        (Just file,Just argv,Just envp) -> do
            rc <- B.useAsCString file $ \filename ->
                withVector argv $ \a -> withVector envp $ \e -> result (cExec filename a e)
            reply rc
        _ -> reply (-14)
    (60,[code]) -> exitImmediately (status code)
    (61,[pid,p,options,usage])
        | p /= 0 && not (M.valid mem p 4) -> reply (-14)
        | usage /= 0 && not (M.valid mem usage 144) -> reply (-14)
        | otherwise -> do
            (rc,st,ru) <- alloca $ \s -> allocaBytes 144 $ \u -> do
                r <- result (cWait (fromIntegral pid) s (fromIntegral options) u)
                if r <= 0 then return (r,B.empty,B.empty) else do
                    a <- B.packCStringLen (castPtr s,4)
                    b <- B.packCStringLen (castPtr u,144)
                    return (r,a,b)
            respond rc $ do
                m <- if p == 0 then Just mem else M.putBytes mem p st
                if usage == 0 then Just m else M.putBytes m usage ru
    (201,[p]) -> do
        t <- cTime nullPtr
        if p == 0 then reply t else respond t (M.store mem p 8 t)
    _ -> reply (-38)
  where
    reply rc = drive fds (resume (rc,mem))
    respond rc = maybe (reply (-14)) (\m -> drive fds (resume (rc,m)))
    open dir p flags mode = case M.cString mem p of
        Nothing -> reply (-14)
        Just path
            | dir /= -100 && Set.notMember dir fds && not (C.isPrefixOf (C.pack "/") path) -> reply (-9)
            | otherwise -> do
                fd <- B.useAsCString path $ \file ->
                    result (cOpen (fromIntegral dir) file (fromIntegral flags) (fromIntegral mode))
                drive (if fd < 0 then fds else Set.insert fd fds) (resume (fd,mem))
    transfer fd p count reading
        | Set.notMember fd fds = reply (-9)
        | not (M.valid mem p count) = reply (-14)
        | reading = do
            (rc,bs) <- allocaBytes (max 1 len) $ \buf -> do
                r <- result (cRead descriptor buf (fromIntegral len))
                b <- B.packCStringLen (castPtr buf, max 0 (fromIntegral r))
                return (r,b)
            respond rc (M.putBytes mem p bs)
        | otherwise = case M.bytes mem p (fromIntegral len) of
            Nothing -> reply (-14)
            Just bs -> writeSome descriptor bs >>= reply
      where
        descriptor = fromIntegral fd
        len = fromIntegral (min count 1048576) :: Int

withVector :: [B.ByteString] -> (Ptr CString -> IO a) -> IO a
withVector xs f = withMany B.useAsCString xs $ \ptrs -> withArray0 nullPtr ptrs f

writeSome :: CInt -> B.ByteString -> IO Int64
writeSome fd bs = B.useAsCStringLen bs $ \(buf,len) ->
    result (cWrite fd buf (fromIntegral len))

writeAll :: B.ByteString -> IO ()
writeAll bs | B.null bs = return ()
writeAll bs = do
    n <- writeSome 1 bs
    if n > 0 then writeAll (B.drop (fromIntegral n) bs) else return ()
