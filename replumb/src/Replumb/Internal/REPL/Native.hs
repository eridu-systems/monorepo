{-# LANGUAGE Trustworthy #-}

-- | Input compiled to optimised object code: declarations, and statements that may loop.
--
-- They are compiled as GHC's own 'GHC.Driver.Main.hscParsedDecls' and 'GHC.Driver.Main.hscParsedStmt' do, up to the code: an object file, which the linker of the RTS takes into the process, instead of bytecode. An object refers to other input by symbol. What earlier input declared has one; what a statement bound is only a value on the heap, so the first object that uses it gets a symbol made for it, a closure that gives the value ('stand').
--
-- Every closure with a symbol stays in the interpreter's table for as long as its name is in use, which keeps the garbage collector from taking what it was evaluated to.
module Replumb.Internal.REPL.Native (
    initialise,
    declarations,
    statement,
    forgetExpressions,
    hasLoop,
) where

import Control.Exception qualified as Exception
import Control.Monad qualified as Monad
import Control.Monad.IO.Class qualified as MonadIO
import Data.Data qualified as Data
import Data.Either qualified as Either
import Data.Foldable qualified as Foldable
import Data.IORef qualified as IORef
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Foreign.Ptr qualified as Foreign
import Foreign.StablePtr qualified as Foreign
import GHC qualified
import GHC.Builtin.Names qualified as GHC (mkInteractiveModule)
import GHC.ByteCode.Linker qualified as GHC (nameToCLabel)
import GHC.Core qualified as GHC (Bind (..), Expr (..), bindersOfBinds, rhssOfBind)
import GHC.Core.ConLike qualified as GHC (ConLike (..))
import GHC.Core.DataCon qualified as GHC (dataConWorkId)
import GHC.Core.FVs qualified as GHC (exprsSomeFreeVarsList)
import GHC.Core.Make qualified as GHC (mkIntExpr)
import GHC.Core.SimpleOpt qualified as GHC (simpleOptExpr)
import GHC.Core.TyCon qualified as GHC (isImplicitTyCon)
import GHC.Core.Type qualified as GHC (definitelyUnliftedType)
import GHC.Core.Utils qualified as Core (exprType)
import GHC.Data.FastString qualified as GHC (FastString, fsLit, unpackFS)
import GHC.Driver.Config qualified as GHC (initSimpleOpts)
import GHC.Driver.DynFlags qualified as GHC (gopt_unset)
import GHC.Driver.Env qualified as GHC (hscActiveUnitId, hscInterp, runInteractiveHsc)
import GHC.Driver.Env.Types qualified as GHC (HscEnv (..))
import GHC.Driver.Errors.Types qualified as GHC (hoistDsMessage, hoistTcRnMessage)
import GHC.Driver.Main qualified as GHC (generateFreshByteCode, getHscEnv, hscAddSptEntries, hscCompileCoreExpr, hscDesugar', hscGenHardCode, hscSimplify, hscTcRcLookupName, hscTidy, ioMsgMaybe, mkCgInteractiveGuts)
import GHC.Driver.Phases qualified as GHC (StopPhase (..))
import GHC.Driver.Pipeline qualified as GHC (asPipeline, mkPipeEnv, runPipeline)
import GHC.Driver.Pipeline.Monad qualified as GHC (PipelineOutput (..))
import GHC.Driver.Session qualified as GHC (updOptLevel)
import GHC.HsToCore qualified as GHC (deSugarExpr)
import GHC.Iface.Env qualified as GHC (lookupNameCache)
import GHC.Linker.Loader qualified as GHC (deleteFromLoadedEnv, extendLoadedEnv, getLoaderState, initLoaderState, loadDecls, loadPackages)
import GHC.Linker.Types qualified as GHC (LinkerEnv (..), LoaderState (..))
import GHC.Runtime.Context qualified as GHC (InteractiveContext (..), extendInteractiveContext)
import GHC.Runtime.Interpreter qualified as GHC (loadObj, lookupClosure, mkFinalizedHValue, resolveObjs, unloadObj, wormhole)
import GHC.Runtime.Interpreter.Types qualified as GHC (Interp)
import GHC.Tc.Module qualified as GHC (tcRnDeclsi, tcRnStmt)
import GHC.Tc.Types qualified as GHC (TcGblEnv (..))
import GHC.Types.Fixity.Env qualified as GHC (FixityEnv)
import GHC.Types.Id qualified as GHC (isDFunId, isId, mkExportedVanillaId, setIdInfo)
import GHC.Types.Id.Info qualified as GHC (vanillaIdInfo)
import GHC.Types.Name qualified as GHC (getOccString, mkExternalName, nameModule_maybe, nameOccName)
import GHC.Types.Name.Env qualified as GHC (emptyNameEnv, lookupNameEnv, nonDetNameEnvElts)
import GHC.Types.Name.Occurrence qualified as GHC (isDerivedOccName, mkVarOcc, occNameFS)
import GHC.Types.Name.Reader qualified as GHC (RdrName (..))
import GHC.Types.Name.Set qualified as GHC (NameSet, elemNameSet, emptyNameSet, extendNameSetList, mkNameSet)
import GHC.Types.TyThing qualified as GHC (tyThingId)
import GHC.Types.TypeEnv qualified as GHC (typeEnvIds)
import GHC.Types.Unique.Supply qualified as GHC (uniqFromTag)
import GHC.Unit.Module.ModDetails qualified as GHC (ModDetails (..))
import GHC.Unit.Module.ModGuts qualified as GHC (CgGuts (..), ModGuts (..))
import GHC.Unit.Types qualified as GHC (isInteractiveModule, moduleUnitId)
import GHC.Utils.TmpFs qualified as GHC (TempFileLifetime (..), newTempName)
import GHCi.ObjLink qualified as ObjLink
import Replumb.Exception qualified as Exception (trySynchronous)
import Replumb.Internal.REPL.Bridge qualified as Bridge
import Replumb.Internal.REPL.Docs qualified as Docs
import System.Directory qualified as Directory
import System.IO.Unsafe qualified as Unsafe

-- | Has the garbage collector take what objects evaluate to once nothing uses it. It has to come before GHC starts the linker, which keeps all of it for as long as the process lives. The linker is the process's, and has no lock while it starts.
initialise :: IO ()
initialise = Exception.evaluate initialised

initialised :: ()
initialised = Unsafe.unsafePerformIO (ObjLink.initObjLinker ObjLink.DontRetainCAFs)
{-# NOINLINE initialised #-}

-- | Compiles the declarations and puts them into the scope, and gives the names that they define.
declarations :: [GHC.LHsDecl GHC.GhcPs] -> GHC.Ghc [GHC.Name]
declarations parsed = do
    session <- GHC.getSession
    let scope = GHC.hsc_IC session
        flags = GHC.ic_dflags scope
    (things, after) <- MonadIO.liftIO (GHC.runInteractiveHsc session{GHC.hsc_IC = scope{GHC.ic_dflags = optimised flags}} (compiled flags))
    GHC.setSession session{GHC.hsc_IC = after{GHC.ic_dflags = flags}}
    pure (filter (not . GHC.isDerivedOccName . GHC.nameOccName) (map GHC.getName things))
  where
    compiled flags = do
        environment <- GHC.getHscEnv
        checked <- GHC.ioMsgMaybe (GHC.hoistTcRnMessage (GHC.tcRnDeclsi environment parsed))
        -- Only what is exported outlives the optimiser, which is nothing but @main@ where that is in scope.
        MonadIO.liftIO (IORef.modifyIORef' (GHC.tcg_keep checked) (`GHC.extendNameSetList` map GHC.getName (GHC.typeEnvIds (GHC.tcg_type_env checked))))
        desugared <- GHC.hscDesugar' nowhere checked
        MonadIO.liftIO do
            Docs.keep environment checked
            plugins <- IORef.readIORef (GHC.tcg_th_coreplugins checked)
            simplified <- GHC.hscSimplify environment plugins desugared
            (guts, details) <- GHC.hscTidy environment simplified
            Exception.trySynchronous (loadObject environment guts >>= keep (GHC.hscInterp environment)) >>= Either.either (\_ -> loadBytecode environment{GHC.hsc_dflags = flags} guts) pure
            GHC.hscAddSptEntries environment (GHC.cg_spt_entries guts)
            -- Without what the optimiser made of parts of them.
            let written = GHC.mkNameSet (filter GHC.isExternalName (map GHC.getName (GHC.bindersOfBinds (GHC.mg_binds desugared))))
                values = [identifier | identifier <- GHC.bindersOfBinds (GHC.cg_binds guts), GHC.elemNameSet (GHC.getName identifier) written, not (GHC.isDFunId identifier || GHC.isImplicitId identifier)]
                !defaults = GHC.tcg_default checked
                !fixities = GHC.tcg_fix_env checked
                !classes = GHC.md_insts details
                !families = GHC.md_fam_insts details
                things = map GHC.AnId values <> map GHC.ATyCon (filter (not . GHC.isImplicitTyCon) (GHC.mg_tcs simplified)) <> map (GHC.AConLike . GHC.PatSynCon) (GHC.mg_patsyns simplified)
            -- What is left unevaluated here would hold on to all of the compilation.
            Foldable.traverse_ Exception.evaluate things
            Foldable.traverse_ Exception.evaluate families
            pure (things, GHC.extendInteractiveContext (GHC.hsc_IC environment) things classes families defaults fixities)

-- | Compiles the statement as 'GHC.Driver.Main.hscParsedStmt' does.
statement :: GHC.HscEnv -> GHC.GhciLStmt GHC.GhcPs -> IO (Maybe ([GHC.Id], GHC.ForeignHValue, GHC.FixityEnv))
statement session parsed = GHC.runInteractiveHsc session{GHC.hsc_IC = (GHC.hsc_IC session){GHC.ic_dflags = optimised flags}} do
    environment <- GHC.getHscEnv
    (identifiers, checked, fixities) <- GHC.ioMsgMaybe (GHC.hoistTcRnMessage (GHC.tcRnStmt environment parsed))
    core <- GHC.ioMsgMaybe (GHC.hoistDsMessage (GHC.deSugarExpr environment checked))
    empty <- GHC.ioMsgMaybe (GHC.hoistTcRnMessage (GHC.tcRnDeclsi environment [])) >>= GHC.hscDesugar' nowhere
    MonadIO.liftIO do
        unique <- GHC.uniqFromTag 'I'
        -- The simplifier leaves what has to be inlined, unsafeCoerce# here, to the desugarer of modules, which does this.
        let body = GHC.simpleOptExpr (GHC.initSimpleOpts (GHC.hsc_dflags environment)) core
            module_ = GHC.mkInteractiveModule (show unique)
            name = GHC.mkExternalName unique module_ (GHC.mkVarOcc "statement") GHC.noSrcSpan
            compiled = do
                (guts, _) <- GHC.hscSimplify environment [] empty{GHC.mg_module = module_, GHC.mg_binds = [GHC.NonRec (GHC.mkExportedVanillaId name (Core.exprType core)) body]} >>= GHC.hscTidy environment
                -- It stays loaded: the collector would free code that a function among the statement's values still has.
                linked <- loadObject environment guts
                maybe (unlinkable "the statement is missing") pure (lookup name linked.closures)
            interpreted = (\(value, _, _) -> value) <$> GHC.hscCompileCoreExpr environment{GHC.hsc_dflags = flags} GHC.noSrcSpan core
        value <- Exception.trySynchronous compiled >>= Either.either (const interpreted) pure
        pure (Just (identifiers, value, fixities))
  where
    flags = GHC.ic_dflags (GHC.hsc_IC session)

-- | Takes the code of expressions, which GHC compiles under a name that no input can use, out of the interpreter: evaluated, it holds on to its value.
forgetExpressions :: GHC.Ghc ()
forgetExpressions = do
    interpreter <- GHC.hscInterp <$> GHC.getSession
    let closures = maybe GHC.emptyNameEnv (GHC.closure_env . GHC.linker_env) <$> GHC.getLoaderState interpreter
    MonadIO.liftIO do
        expressions <- filter ((== GHC.fsLit "BCO_toplevel") . GHC.occNameFS . GHC.nameOccName) . map fst . GHC.nonDetNameEnvElts <$> closures
        Monad.unless (null expressions) do
            GHC.deleteFromLoadedEnv interpreter expressions
            -- Unevaluated, the table would hold on to them.
            closures >>= Monad.void . Exception.evaluate

-- | Whether the code has a function or a list of its own that a loop may run over. Other code gains nothing from being optimised, and runs sooner if it isn't.
hasLoop :: (Data.Data code) => code -> Bool
hasLoop code = maybe False loops (Data.cast code) || maybe False isFunction (Data.cast code) || or (Data.gmapQ hasLoop code)
  where
    loops :: GHC.HsExpr GHC.GhcPs -> Bool
    loops = \case
        GHC.HsLam{} -> True
        GHC.ArithSeq{} -> True
        GHC.SectionL{} -> True
        GHC.SectionR{} -> True
        GHC.HsDo _ GHC.ListComp _ -> True
        _ -> False
    isFunction :: GHC.Match GHC.GhcPs (GHC.LHsExpr GHC.GhcPs) -> Bool
    isFunction match = not (null (GHC.unLoc (GHC.m_pats match)))

-- Object code yields at each function, so that a loop that allocates nothing can be interrupted, and doesn't keep the garbage collector and with it every other thread waiting.
optimised :: GHC.DynFlags -> GHC.DynFlags
optimised flags = (GHC.updOptLevel 1 flags{GHC.backend = GHC.ncgBackend}) `GHC.gopt_unset` GHC.Opt_OmitYields

-- For what an object can't be made of or linked: a declaration with C of its own, or one that uses a type which is bytecode.
loadBytecode :: GHC.HscEnv -> GHC.CgGuts -> IO ()
loadBytecode environment guts = GHC.generateFreshByteCode environment (GHC.moduleName (GHC.cg_module guts)) (GHC.mkCgInteractiveGuts guts) nowhere >>= Monad.void . GHC.loadDecls (GHC.hscInterp environment) environment GHC.noSrcSpan

loadObject :: GHC.HscEnv -> GHC.CgGuts -> IO Linked
loadObject environment guts = do
    GHC.initLoaderState interpreter environment
    GHC.loadPackages interpreter environment (List.nub [GHC.moduleUnitId module_ | Just module_ <- map (GHC.nameModule_maybe . GHC.getName) used, not (GHC.isInteractiveModule module_), GHC.moduleUnitId module_ /= GHC.hscActiveUnitId environment])
    known <- IORef.readIORef symbols
    let lacking = [identifier | identifier <- used, Just module_ <- [GHC.nameModule_maybe (GHC.getName identifier)], GHC.isInteractiveModule module_, module_ /= GHC.cg_module guts, not (GHC.elemNameSet (GHC.getName identifier) known)]
    Foldable.for_ (Map.toList (Map.fromListWith (<>) [(GHC.nameModule (GHC.getName identifier), [identifier]) | identifier <- lacking])) \(module_, identifiers) -> stand environment guts{GHC.cg_module = module_, GHC.cg_binds = [], GHC.cg_tycons = [], GHC.cg_ccs = [], GHC.cg_spt_entries = [], GHC.cg_modBreaks = Nothing} identifiers
    linkObject environment guts
  where
    interpreter = GHC.hscInterp environment
    used = filter GHC.isId (GHC.exprsSomeFreeVarsList (const True) (concatMap GHC.rhssOfBind (GHC.cg_binds guts)))

-- | Makes symbols for values that a statement bound, given an empty module of the statement's name.
stand :: GHC.HscEnv -> GHC.CgGuts -> [GHC.Id] -> IO ()
stand environment empty identifiers = do
    known <- maybe GHC.emptyNameEnv (GHC.closure_env . GHC.linker_env) <$> GHC.getLoaderState interpreter
    held <- bridge 'Bridge.held
    reach <- bridge 'Bridge.reach
    GHC.loadPackages interpreter environment [GHC.moduleUnitId (GHC.nameModule (GHC.getName held))]
    made <- Monad.forM identifiers \identifier -> case GHC.lookupNameEnv known (GHC.getName identifier) of
        Just (_, value) | not (hasBytes identifier || GHC.isDataConWorkId identifier) -> do
            stable <- GHC.wormhole interpreter value >>= Foreign.newStablePtr
            unique <- GHC.uniqFromTag 'H'
            let Foreign.IntPtr address = Foreign.ptrToIntPtr (Foreign.castStablePtrToPtr stable)
                applied function argument = GHC.App (GHC.App (GHC.Var function) (GHC.Type (GHC.idType identifier))) argument
                box = applied held (GHC.mkIntExpr (GHC.targetPlatform (GHC.hsc_dflags environment)) (fromIntegral address))
                boxed = GHC.mkExportedVanillaId (GHC.mkExternalName unique (GHC.cg_module empty) (GHC.mkVarOcc (GHC.getOccString identifier <> " held")) GHC.noSrcSpan) (Core.exprType box)
            pure (stable, boxed, [GHC.NonRec boxed box, GHC.NonRec (GHC.setIdInfo identifier GHC.vanillaIdInfo) (applied reach (GHC.Var boxed))])
        _ -> unlinkable ("nothing to link " <> GHC.getOccString identifier <> " to")
    linkObject environment empty{GHC.cg_binds = concat [bindings | (_, _, bindings) <- made]} >>= keep interpreter
    Foldable.for_ made \(stable, boxed, _) -> do
        closureOf interpreter boxed >>= Foldable.traverse_ (\closure -> GHC.wormhole interpreter closure >>= Exception.evaluate)
        Foreign.freeStablePtr stable
  where
    interpreter = GHC.hscInterp environment
    bridge name = case Bridge.original name of
        GHC.Orig module_ occurrence -> GHC.lookupNameCache (GHC.hsc_NC environment) module_ occurrence >>= GHC.hscTcRcLookupName environment >>= maybe (unlinkable "the bridge is missing") (pure . GHC.tyThingId)
        _ -> unlinkable "the bridge is missing"

-- | An object in the process.
data Linked = Linked {closures :: [(GHC.Name, GHC.ForeignHValue)], names :: [GHC.Name]}

-- | Has later input find what the object defines. A name left unevaluated would hold on to the code it is of.
keep :: GHC.Interp -> Linked -> IO ()
keep interpreter linked = do
    Foldable.traverse_ (Exception.evaluate . fst) linked.closures
    Foldable.traverse_ Exception.evaluate linked.names
    GHC.extendLoadedEnv interpreter linked.closures
    IORef.atomicModifyIORef' symbols \known -> (GHC.extendNameSetList known linked.names, ())

linkObject :: GHC.HscEnv -> GHC.CgGuts -> IO Linked
linkObject environment guts = do
    assembly <- GHC.newTempName (GHC.hsc_logger environment) (GHC.hsc_tmpfs environment) (GHC.tmpDir (GHC.hsc_dflags environment)) GHC.TFL_CurrentModule "s"
    unique <- GHC.uniqFromTag 'O'
    -- The linker ignores an object from a path that it has had one from, and a directory of GHC's that is gone gives its name to another REPL's.
    let object = assembly <> "." <> show unique <> ".o"
    flip Exception.finally (Foldable.traverse_ Directory.removePathForcibly [assembly, object]) do
        (_, stub, foreigns, _, _) <- GHC.hscGenHardCode environment guts nowhere assembly
        Monad.unless (null stub && null foreigns) (unlinkable "the declarations have C of their own")
        assemble environment assembly >>= maybe (unlinkable "it wasn't assembled") (`Directory.renameFile` object)
        GHC.loadObj interpreter object
        resolved <- GHC.resolveObjs interpreter
        Monad.unless (GHC.succeeded resolved) (GHC.unloadObj interpreter object >> unlinkable "a symbol is missing")
    closures <- traverse (\identifier -> closureOf interpreter identifier >>= maybe (unlinkable "a symbol is missing") (pure . (GHC.getName identifier,))) [identifier | identifier <- GHC.bindersOfBinds (GHC.cg_binds guts), GHC.isExternalName (GHC.getName identifier), not (hasBytes identifier)]
    pure Linked{closures, names = map GHC.getName (GHC.bindersOfBinds (GHC.cg_binds guts) <> map GHC.dataConWorkId (concatMap GHC.tyConDataCons (GHC.cg_tycons guts)))}
  where
    interpreter = GHC.hscInterp environment

-- | Assembles the file without C's preprocessor, which a GHC may come without.
assemble :: GHC.HscEnv -> FilePath -> IO (Maybe FilePath)
assemble environment assembly = GHC.runPipeline (GHC.hsc_hooks environment) (GHC.asPipeline False (GHC.mkPipeEnv GHC.NoStop assembly Nothing (GHC.Temporary GHC.TFL_GhcSession)) environment Nothing assembly)

-- What input made that has a symbol. The linker is the process's, and complains on standard error when it is asked for one that it lacks.
symbols :: IORef.IORef GHC.NameSet
symbols = Unsafe.unsafePerformIO (IORef.newIORef GHC.emptyNameSet)
{-# NOINLINE symbols #-}

closureOf :: GHC.Interp -> GHC.Id -> IO (Maybe GHC.ForeignHValue)
closureOf interpreter identifier = GHC.lookupClosure interpreter (GHC.unpackFS (symbol identifier)) >>= traverse (GHC.mkFinalizedHValue interpreter)

symbol :: GHC.Id -> GHC.FastString
symbol identifier =
    GHC.nameToCLabel
        (GHC.getName identifier)
        if
            | hasBytes identifier -> "bytes"
            | GHC.isDataConWorkId identifier -> "con_info"
            | otherwise -> "closure"

-- | Whether it is the text of a string, the one top-level thing of an unlifted type.
hasBytes :: GHC.Id -> Bool
hasBytes = GHC.definitelyUnliftedType . GHC.idType

unlinkable :: String -> IO a
unlinkable = Exception.throwIO . GHC.ProgramError

nowhere :: GHC.ModLocation
nowhere = GHC.OsPathModLocation{GHC.ml_hs_file_ospath = Nothing, GHC.ml_hi_file_ospath = none, GHC.ml_dyn_hi_file_ospath = none, GHC.ml_obj_file_ospath = none, GHC.ml_dyn_obj_file_ospath = none, GHC.ml_hie_file_ospath = none}
  where
    none = error "input has no files"
