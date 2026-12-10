module SimFileUtils ( analyzeBluesimDependencies
                    , codeGenOptionDescr
                    ) where

import Id(Id,getIdBaseString)
import Flags(Flags(..))
import SimPackage
import SimPrimitiveModules(isPrimitiveModule)
import ASyntax(AVInst(..))
import ABinUtil(ABinMap)
import VModInfo(VModInfo(..), getVNameString)
import Version(bscVersionStr)
import FileNameUtil
import ErrorUtil(internalError)

import System.Directory(getModificationTime)
import System.Posix.Files(fileExist)
import Data.Time.Clock(UTCTime)
import System.IO(openFile, hGetContents, hClose, IOMode(..))
import Control.Monad(filterM)
import Control.Exception(bracketOnError, catch, IOException)
import Data.List(delete,find,intercalate,isPrefixOf)
import qualified Data.Map as M

-- import Debug.Trace(traceM)

getModTime :: FilePath -> IO (Maybe UTCTime)
getModTime f = catch (Just <$> getModificationTime f) ignoreIO
  where
    ignoreIO :: IOException -> IO (Maybe UTCTime)
    ignoreIO _ = return Nothing

-- Settings that make an object unreusable under a different setting (isStale
-- checks these before reuse).  blockCodegen (-c mode) is omitted: its output
-- equals the submodule form (see DEVELOP.md).  "top" marks top form (the
-- form the -e link's schedule and model_ expect), so a block-form artifact
-- can never be taken as a link's top, nor vice versa.
codeGenOptionDescr :: Flags -> Bool -> Maybe (String, [(String, Integer)]) -> String
codeGenOptionDescr flags is_top mspec =
    unwords $ [ "Generation options:" ] ++
              (if (keepFires flags) then ["keep-fires"] else []) ++
              (if is_top then ["top"] else []) ++
              (if (is_top && (genSysC flags)) then ["sysc-top"] else []) ++
              -- with -dump-formats none the per-signal waveform dumping
              -- code is not generated, so such objects cannot be reused
              -- when a format is enabled (or vice versa); the generated
              -- code is the same for all formats, so which format does
              -- not matter, only whether any is enabled
              (if (any (`elem` ["vcd", "fst"]) (dumpFormats flags))
               then [] else ["no-wave-dump"]) ++
              -- ASAny lowering happens at codegen time (SimPackageOpt and
              -- SimBlocksToC read unSpecTo), so an object generated under
              -- a different -unspecified-to must not be reused: its bytes
              -- would silently dishonor the link's requested lowering
              [ "unspec-" ++ unSpecTo flags ] ++
              -- Include template provenance for specialized modules so a
              -- stale object from an unrelated module or different template
              -- parameters with the same name is never silently reused.
              case mspec of
                Nothing -> []
                Just (tmpl, binds) ->
                    [ "spec-" ++ tmpl ++ "(" ++
                      intercalate "," [ p ++ "=" ++ show v | (p, v) <- binds ] ++
                      ")" ]

readCodeGenOptionDescr :: FilePath -> IO (Maybe String)
readCodeGenOptionDescr f =
    do ok <- fileExist f
       if ok
        then do bracketOnError (openFile f ReadMode)
                               (\hdl -> do hClose hdl
                                           return Nothing)
                               (\hdl -> do content <- hGetContents hdl
                                           let search_window = take 15 (lines content)
                                               comment = find ("/* Generation options: " `isPrefixOf`) search_window
                                           comment `seq` hClose hdl
                                           return comment)
        else return Nothing

isStale :: Flags -> FilePath -> ABinMap -> Id -> SimPackage -> IO Bool
isStale flags prefix ba_map top_pkg pkg =
    if (sp_version pkg /= bscVersionStr True)
    then return True
    else let name = getIdBaseString (sp_name pkg)
         in case (M.lookup name ba_map) of
              Nothing        -> internalError $ "isStale: unknown package " ++ name
              (Just ba_file) -> do h_file <- genFileName mkHName (cdir flags) "" name
                                   cxx_file <- genFileName mkCxxName (cdir flags) "" name
                                   o_file <- genFileName mkObjName (cdir flags) "" name
                                   ba_time <- getModTime ba_file
                                   h_time <- getModTime h_file
                                   cxx_time <- getModTime cxx_file
                                   obj_time <- getModTime o_file
                                   let stale_time =
                                        case (ba_time, h_time, obj_time) of
                                          (Just t_ba, Just t_h, Just t_o) ->
                                              (t_h < t_ba) || (t_o < t_ba) || (t_o < t_h) ||
                                              maybe False (\t_cxx -> t_cxx < t_ba || t_o < t_cxx) cxx_time
                                          _ -> True
                                   cg_opt <- readCodeGenOptionDescr h_file
                                   let is_top = (sp_name pkg) == top_pkg
                                       cg_tgt = Just ("/* " ++ (codeGenOptionDescr flags is_top (sp_spec_of pkg)) ++ " */")
                                       stale_options = cg_opt /= cg_tgt
                                   return $ stale_time || stale_options

remove_stale :: M.Map String [String] -> [String] -> [String] -> [String]
remove_stale _     []   _      = []
remove_stale _     pkgs []     = pkgs
remove_stale feeds pkgs (x:xs) =
    if (x `elem` pkgs)
    then let invalidated = maybe [] id (M.lookup x feeds)
         in remove_stale feeds (delete x pkgs) (invalidated ++ xs)
    else remove_stale feeds pkgs xs

analyzeBluesimDependencies :: Flags -> SimSystem -> FilePath -> IO [String]
analyzeBluesimDependencies flags sim_system prefix =
    do let pkgs = M.elems (ssys_packages sim_system)
           ba_map = ssys_filemap sim_system
           influences pkg = let pname = getIdBaseString (sp_name pkg)
                                insts = [ name
                                        | i <- M.elems (sp_state_instances pkg)
                                        , let name = getVNameString (vName (avi_vmi i))
                                        , not (isPrimitiveModule name)
                                        ]
                            in map (\x -> (x,[pname])) insts
           feeds = M.fromListWith (++) (concatMap influences pkgs)
           top_mod = ssys_top sim_system
       stale_pkgs <- filterM (isStale flags prefix ba_map top_mod) pkgs
       let all_pkg_names = map (getIdBaseString . sp_name) pkgs
           stale_pkg_names = map (getIdBaseString . sp_name) stale_pkgs
           reusable = remove_stale feeds all_pkg_names stale_pkg_names
       return reusable
