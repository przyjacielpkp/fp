import Control.Monad.IO.Class (MonadIO, liftIO)
import System.Directory (listDirectory, doesFileExist, doesDirectoryExist)
import System.Environment
import System.FilePath (takeExtension)
import Data.List


contains :: String -> String -> Bool
contains str substr = any (isPrefixOf substr) (tails str)

class (Monad m) => FindWorker m where
    listFiles :: FilePath -> m[FilePath]
    isFile:: FilePath -> m Bool
    isDir :: FilePath -> m Bool
    readFileM:: FilePath -> m String
    findFile :: String -> FilePath -> m [(Int, String)]
    findDir :: String -> FilePath -> m [(FilePath, [(Int, String)])]


instance FindWorker IO where
    listFiles = listDirectory
    readFileM = readFile
    isFile = doesFileExist
    isDir = doesDirectoryExist

    findFile key path = do
        fileStatus <- isFile path
        if fileStatus
        then do
            input <- readFileM path
            let enumLines = zip [1..] (lines input)
                result = [(i, line) | (i, line) <- enumLines, contains line key]
            return result
        else return []

    findDir key path = do
       dirStatus <- isDir path
       if dirStatus
       then do
           paths <- listFiles path
           let goodPaths = filter (\p -> takeExtension p == ".txt") paths
           results <- mapM (\path -> do
               fileResult <- findFile key path
               return(path, fileResult )) goodPaths
           return [(path, fileResult) | (path, fileResult) <- results, not (null results)]
       else return []

runFile :: (FindWorker m, MonadIO m) => String -> FilePath -> m ()
runFile key path = do
  result <- findFile key path
  liftIO $ if null result
    then putStrLn $ "[File] nothing found in " ++ key ++ "' in " ++ path
    else do
      mapM_ (\(i, line) ->
        putStrLn $ path ++ " show i " ++ show i ++ ": " ++ line) result

runDir:: (FindWorker m, MonadIO m) => String -> FilePath -> m ()
runDir key path = do
    resultsAll <- findDir key path
    liftIO $ if null resultsAll
    then putStrLn $ "[Dir] Nothing found in "  ++ key ++ " in " ++ path
    else do
      mapM_ (\(filePath, result) ->
        mapM_ (\(i, line) ->
          putStrLn $ filePath ++ "  Line " ++ show i ++ ": " ++ line) result
        ) resultsAll

main:: IO()
main = do
    args <- getArgs
    case args of
        [key, dir] -> runDir key dir
        _ -> putStrLn "args error"