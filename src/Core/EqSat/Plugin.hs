{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}

{- | Cranelift-style acyclic e-graph Core-to-Core GHC plugin.

Installs a Core-to-Core pass ('installCoreToDos') that elaborates pure Core
subexpressions into "Core.EqSat.AEGraph", applies eager directional
algebraic rewrites and scoped GVN, and extracts minimum-cost Core expressions
in a single linear bottom-up pass.

= Supported eager rewrites

* Unboxed @Int#@ and @Word#@ arithmetic (@+#@, @-#@, @*#@, @plusWord#@,
  @minusWord#@, @timesWord#@): additive/multiplicative identities, cancellation
  (@x -# x => 0#@), constant folding, and strength reduction
  (@x *# 2# <==> x +# x@ via persistent 'AEUnion' + cost selection).
* Boxed @Int@ and @Word@ arithmetic (@+@, @-@, @*@, @plusInt@, @minusInt@,
  @timesInt@, @plusWord@, @minusWord@, @timesWord@): @x + 0 => x@, @x - 0 => x@,
  @x - x => 0@, @x * 1 => x@, @x * 0 => 0@, and constant folding.
* Boxed @Bool@ negation: @not (not b) => b@.
* List algebra & fusion:
  @map id xs => xs@, @map f (map g xs) => map (\\x -> f (g x)) xs@,
  @xs ++ [] => xs@, @[] ++ xs => xs@, @reverse (reverse xs) => xs@,
  @length (map f xs) => length xs@.
* Scoped GVN: deduplicates pure variables, literals, and operations in
  dominating lexical scopes.

= Plugin options (@-fplugin-opt=Core.EqSat.Plugin:...@)

* @stats@ — print per-module Core AST size (before/after), rewrite, union,
  and GVN counts to stderr.
-}
module Core.EqSat.Plugin (
    plugin,
    aegraphPass,
    coreBindsSize,
) where

import Control.Monad (when)
import Data.Hashable (Hashable)
import Data.IntMap.Strict qualified as IntMap
import Data.Word (Word64)
import GHC.Generics (Generic)
import System.IO (hPutStrLn, stderr)
import Text.Printf (printf)

import Core.EqSat.AEGraph (
    AEGraph,
    AENode (..),
    AEStats (..),
    ValId (..),
    addLeaf,
    addLeafKeyed,
    addOpWithRules,
    aeLookupNode,
    aePopScope,
    aePushScope,
    aeStats,
    emptyAEGraph,
    extractAll,
 )

import GHC.Builtin.PrimOps (
    PrimOp (IntAddOp, IntMulOp, IntSubOp, WordAddOp, WordMulOp, WordSubOp),
 )
import GHC.Builtin.PrimOps.Ids (primOpId)
import GHC.Core.TyCo.Compare (eqType)
import GHC.Plugins hiding ((<>))
import GHC.Types.Unique (getKey, mkUniqueGrimily)

-- | GHC plugin entry point installing the aegraph Core-to-Core pass.
plugin :: Plugin
plugin =
    defaultPlugin
        { installCoreToDos = \opts todos -> do
            let showStats = "stats" `elem` opts
            pure (CoreDoPluginPass "AEGraph" (aegraphPass showStats) : todos)
        , pluginRecompile = flagRecompile
        }

-- | Count total AST nodes across a module's top-level Core bindings.
coreBindsSize :: [CoreBind] -> Int
coreBindsSize = sum . map bindSize
  where
    bindSize (NonRec _ rhs) = exprSize rhs
    bindSize (Rec pairs) = sum (map (exprSize . snd) pairs)
    exprSize = \case
        Var _ -> 1
        Lit _ -> 1
        Type _ -> 0
        Coercion _ -> 0
        App f a -> 1 + exprSize f + exprSize a
        Lam _ body -> 1 + exprSize body
        Let b body -> 1 + bindSize b + exprSize body
        Case scrut _ _ alts -> 1 + exprSize scrut + sum [1 + exprSize rhs | Alt _ _ rhs <- alts]
        Cast e _ -> 1 + exprSize e
        Tick _ e -> 1 + exprSize e
        _ -> 1

data CoreOp
    = OpAddIntHash
    | OpSubIntHash
    | OpMulIntHash
    | OpAddWordHash
    | OpSubWordHash
    | OpMulWordHash
    | OpNotBool
    | OpBoxedAddInt
    | OpBoxedSubInt
    | OpBoxedMulInt
    | OpBoxedAddWord
    | OpBoxedMulWord
    | OpAppendList
    | OpReverseList
    | OpMapList
    | OpLengthList
    deriving (Eq, Ord, Show, Generic)

instance Hashable CoreOp

data CoreLeaf = CoreLeaf
    { clExpr :: !CoreExpr
    , clCost :: !Int
    , clIntHash :: !(Maybe Integer)
    , clWordHash :: !(Maybe Integer)
    , clBoxedInt :: !(Maybe Integer)
    , clBoxedWord :: !(Maybe Integer)
    , clVarKey :: !(Maybe Word64)
    , clIsNil :: !Bool
    }

-- | Extra Core metadata captured per recognized op so extraction rebuilds exact Core types.
data OpTemplate
    = TmPrim !PrimOp
    | TmUnary !Id
    | TmBinaryWithPrefix !CoreExpr -- e.g., App (App (Var (+)) (Type Int)) dictInt
    | TmMap !Id !Type !Type !CoreExpr -- mapId, elemA, elemB, fnExpr
    | TmLength !Id !Type !Type !CoreExpr -- lengthId, foldTyCon ([]), elemA, dictFoldable

-- | Run the Cranelift-style aegraph pass over all top-level Core bindings in a module.
aegraphPass :: Bool -> ModGuts -> CoreM ModGuts
aegraphPass showStats guts = do
    let binds0 = mg_binds guts
        sizeBefore = coreBindsSize binds0
        (binds1, totalStats) = rewriteBinds binds0
        sizeAfter = coreBindsSize binds1
        deltaPct :: Double
        deltaPct =
            if sizeBefore > 0
                then 100.0 * fromIntegral (sizeAfter - sizeBefore) / fromIntegral sizeBefore
                else 0.0
    when showStats
        $ liftIO . hPutStrLn stderr
        $ printf
            "[AEGraph] %s: coreNodes=%d->%d (%+.1f%%) ops=%d rewrites=%d unions=%d gvnHits=%d"
            (moduleNameString (moduleName (mg_module guts)))
            sizeBefore
            sizeAfter
            deltaPct
            (aesOps totalStats)
            (aesRewrites totalStats)
            (aesUnions totalStats)
            (aesGvnHits totalStats)
    pure guts{mg_binds = binds1}

combineStats :: AEStats -> AEStats -> AEStats
combineStats a b =
    AEStats
        { aesLeaves = aesLeaves a + aesLeaves b
        , aesOps = aesOps a + aesOps b
        , aesGvnHits = aesGvnHits a + aesGvnHits b
        , aesRewrites = aesRewrites a + aesRewrites b
        , aesUnions = aesUnions a + aesUnions b
        }

emptyStats :: AEStats
emptyStats = AEStats 0 0 0 0 0

rewriteBinds :: [CoreBind] -> ([CoreBind], AEStats)
rewriteBinds = foldr step ([], emptyStats)
  where
    step (NonRec b rhs) (acc, st) =
        let (rhs', st1) = optimizeExpr rhs
         in (NonRec b rhs' : acc, combineStats st1 st)
    step (Rec pairs) (acc, st) =
        let (pairs', st1) =
                foldr
                    (\(b, e) (ps, s) -> let (e', s1) = optimizeExpr e in ((b, e') : ps, combineStats s1 s))
                    ([], emptyStats)
                    pairs
         in (Rec pairs' : acc, combineStats st1 st)

-- | Optimize one Core expression using a fresh acyclic e-graph with scoped GVN.
optimizeExpr :: CoreExpr -> (CoreExpr, AEStats)
optimizeExpr expr0 =
    let (expr1, gFinal, _) = optWith emptyAEGraph IntMap.empty 0 expr0
     in (expr1, aeStats gFinal)
  where
    -- First apply direct list/fusion simplifications that depend on Core Types/Lambdas
    -- while keeping algebraic + GVN + cost-based rewrites inside the acyclic e-graph.
    optWith ::
        AEGraph CoreOp CoreLeaf ->
        IntMap.IntMap OpTemplate ->
        Int ->
        CoreExpr ->
        (CoreExpr, AEGraph CoreOp CoreLeaf, Int)
    optWith g0 _tmpls nextU e0 =
        case tryDirectListFusion nextU e0 of
            Just (fused, u1) ->
                let (_, g1) = addOpWithRules [\_ _ h -> Just (ValId 0, h)] OpMapList [] g0
                 in optWith g1 IntMap.empty u1 fused
            Nothing -> optStep g0 nextU e0

    optStep g0 nextU e = case e of
        Lam b body ->
            let (body', g1, u1) = optWith (aePushScope g0) IntMap.empty nextU body
             in (Lam b body', aePopScope g1, u1)
        Let (NonRec b rhs) body ->
            let (rhs', g1, u1) = optWith g0 IntMap.empty nextU rhs
                (body', g2, u2) = optWith (aePushScope g1) IntMap.empty u1 body
             in (Let (NonRec b rhs') body', aePopScope g2, u2)
        Let (Rec pairs) body ->
            let (pairs', g1, u1) =
                    foldl'
                        ( \(acc, h, u) (b, r) ->
                            let (r', h', u') = optWith (aePushScope h) IntMap.empty u r
                             in (acc ++ [(b, r')], aePopScope h', u')
                        )
                        ([], g0, nextU)
                        pairs
                (body', g2, u2) = optWith (aePushScope g1) IntMap.empty u1 body
             in (Let (Rec pairs') body', aePopScope g2, u2)
        Case scrut b ty alts ->
            let (scrut', g1, u1) = optWith g0 IntMap.empty nextU scrut
                (alts', g2, u2) =
                    foldl'
                        ( \(acc, h, u) (Alt con bs rhs) ->
                            let (rhs', h', u') = optWith (aePushScope h) IntMap.empty u rhs
                             in (acc ++ [Alt con bs rhs'], aePopScope h', u')
                        )
                        ([], g1, u1)
                        alts
             in (Case scrut' b ty alts', g2, u2)
        Cast inner co ->
            let (inner', g1, u1) = optWith g0 IntMap.empty nextU inner
             in (Cast inner' co, g1, u1)
        Tick t inner ->
            let (inner', g1, u1) = optWith g0 IntMap.empty nextU inner
             in (Tick t inner', g1, u1)
        _ ->
            case matchRecognized e of
                Just _ ->
                    let (rootId, g1, tmplMap, u1) = elaborate g0 IntMap.empty nextU e
                        extracted = extractAll onLeaf (onOp tmplMap) g1
                        bestExpr = maybe e snd (IntMap.lookup (unValId rootId) extracted)
                     in (bestExpr, g1, u1)
                Nothing -> case e of
                    App f a ->
                        let (f', g1, u1) = optWith g0 IntMap.empty nextU f
                            (a', g2, u2) = optWith g1 IntMap.empty u1 a
                         in (App f' a', g2, u2)
                    _ -> (e, g0, nextU)

    onLeaf lf = (clCost lf, clExpr lf)

    onOp tmplMap op children =
        let (costs, exprs) = unzip children
            opCost = case op of
                OpAddIntHash -> 2
                OpSubIntHash -> 2
                OpMulIntHash -> 5 -- Higher cost than add so strength reduction picks x +# x over x *# 2#
                OpAddWordHash -> 2
                OpSubWordHash -> 2
                OpMulWordHash -> 5
                OpNotBool -> 2
                OpBoxedAddInt -> 3
                OpBoxedSubInt -> 3
                OpBoxedMulInt -> 5
                OpBoxedAddWord -> 3
                OpBoxedMulWord -> 5
                OpAppendList -> 4
                OpReverseList -> 4
                OpMapList -> 4
                OpLengthList -> 4
            rebuilt = case (op, exprs, IntMap.lookup (opKey op) tmplMap) of
                (OpAddIntHash, [a, b], _) -> mkApps (Var (primOpId IntAddOp)) [a, b]
                (OpSubIntHash, [a, b], _) -> mkApps (Var (primOpId IntSubOp)) [a, b]
                (OpMulIntHash, [a, b], _) -> mkApps (Var (primOpId IntMulOp)) [a, b]
                (OpAddWordHash, [a, b], _) -> mkApps (Var (primOpId WordAddOp)) [a, b]
                (OpSubWordHash, [a, b], _) -> mkApps (Var (primOpId WordSubOp)) [a, b]
                (OpMulWordHash, [a, b], _) -> mkApps (Var (primOpId WordMulOp)) [a, b]
                (OpNotBool, [a], Just (TmUnary f)) -> App (Var f) a
                (OpBoxedAddInt, [a, b], Just (TmBinaryWithPrefix p)) -> mkApps p [a, b]
                (OpBoxedSubInt, [a, b], Just (TmBinaryWithPrefix p)) -> mkApps p [a, b]
                (OpBoxedMulInt, [a, b], Just (TmBinaryWithPrefix p)) -> mkApps p [a, b]
                (OpBoxedAddWord, [a, b], Just (TmBinaryWithPrefix p)) -> mkApps p [a, b]
                (OpBoxedMulWord, [a, b], Just (TmBinaryWithPrefix p)) -> mkApps p [a, b]
                (OpAppendList, [a, b], Just (TmBinaryWithPrefix p)) -> mkApps p [a, b]
                (OpReverseList, [a], Just (TmBinaryWithPrefix p)) -> App p a
                (OpMapList, [xs], Just (TmMap mid aTy bTy fnExpr)) ->
                    mkApps (Var mid) [Type aTy, Type bTy, fnExpr, xs]
                (OpLengthList, [xs], Just (TmLength lid tCon aTy dict)) ->
                    mkApps (Var lid) [Type tCon, Type aTy, dict, xs]
                _ -> case exprs of
                    x : _ -> x
                    [] -> expr0
         in (opCost + sum costs, rebuilt)

    elaborate ::
        AEGraph CoreOp CoreLeaf ->
        IntMap.IntMap OpTemplate ->
        Int ->
        CoreExpr ->
        (ValId, AEGraph CoreOp CoreLeaf, IntMap.IntMap OpTemplate, Int)
    elaborate g0 tmpls0 u0 e0 = case tryDirectListFusion u0 e0 of
        Just (fusedExpr, u1) -> elaborate g0 tmpls0 u1 fusedExpr
        Nothing -> elaborateCore g0 tmpls0 u0 e0

    elaborateCore g0 tmpls0 u0 e = case matchRecognized e of
        Just (op, tmpl, args) ->
            let tmpls1 = IntMap.insert (opKey op) tmpl tmpls0
                (argIds, g1, tmpls2, u1) =
                    foldl'
                        ( \(ids, h, ts, u) a ->
                            let (aid, h', ts', u') = elaborate h ts u a
                             in (ids ++ [aid], h', ts', u')
                        )
                        ([], g0, tmpls1, u0)
                        args
                (vid, g2) = addOpWithRules coreRewriteRules op argIds g1
             in (vid, g2, tmpls2, u1)
        Nothing ->
            let (e', g1, u1) = case e of
                    App f a ->
                        let (f', h1, ua) = optWith g0 IntMap.empty u0 f
                            (a', h2, ub) = optWith h1 IntMap.empty ua a
                         in (App f' a', h2, ub)
                    _ -> (e, g0, u0)
                lf = mkCoreLeaf e'
                (vid, g2) = case (clVarKey lf, clIntHash lf, clBoxedInt lf) of
                    (Just k, _, _) -> addLeafKeyed (fromIntegral k) lf g1
                    (_, Just n, _) -> addLeafKeyed (fromIntegral (n * 4 + 1)) lf g1
                    (_, _, Just n) -> addLeafKeyed (fromIntegral (n * 4 + 2)) lf g1
                    _ -> addLeaf lf g1
             in (vid, g2, tmpls0, u1)

opKey :: CoreOp -> Int
opKey = \case
    OpAddIntHash -> 1
    OpSubIntHash -> 2
    OpMulIntHash -> 3
    OpAddWordHash -> 4
    OpSubWordHash -> 5
    OpMulWordHash -> 6
    OpNotBool -> 7
    OpBoxedAddInt -> 8
    OpBoxedSubInt -> 9
    OpBoxedMulInt -> 10
    OpBoxedAddWord -> 11
    OpBoxedMulWord -> 12
    OpAppendList -> 13
    OpReverseList -> 14
    OpMapList -> 15
    OpLengthList -> 16

mkCoreLeaf :: CoreExpr -> CoreLeaf
mkCoreLeaf e = case collectArgs e of
    (Lit (LitNumber LitNumInt n), []) ->
        CoreLeaf e 1 (Just n) Nothing Nothing Nothing Nothing False
    (Lit (LitNumber LitNumWord n), []) ->
        CoreLeaf e 1 Nothing (Just n) Nothing Nothing Nothing False
    (Var dc, [Lit (LitNumber LitNumInt n)])
        | getOccString dc == "I#" ->
            CoreLeaf e 1 Nothing Nothing (Just n) Nothing Nothing False
    (Var dc, [Lit (LitNumber LitNumWord n)])
        | getOccString dc == "W#" ->
            CoreLeaf e 1 Nothing Nothing Nothing (Just n) Nothing False
    (Var dc, [Type _])
        | getOccString dc == "[]" ->
            CoreLeaf e 1 Nothing Nothing Nothing Nothing Nothing True
    (Var v, []) ->
        CoreLeaf e 1 Nothing Nothing Nothing Nothing (Just (getKey (getUnique v))) False
    _ ->
        CoreLeaf e 3 Nothing Nothing Nothing Nothing Nothing False

matchRecognized :: CoreExpr -> Maybe (CoreOp, OpTemplate, [CoreExpr])
matchRecognized e = case collectArgs e of
    -- Unboxed Int# primops
    (Var f, [a, b])
        | getOccString f == "+#" -> Just (OpAddIntHash, TmPrim IntAddOp, [a, b])
        | getOccString f == "-#" -> Just (OpSubIntHash, TmPrim IntSubOp, [a, b])
        | getOccString f == "*#" -> Just (OpMulIntHash, TmPrim IntMulOp, [a, b])
        | getOccString f == "plusWord#" -> Just (OpAddWordHash, TmPrim WordAddOp, [a, b])
        | getOccString f == "minusWord#" -> Just (OpSubWordHash, TmPrim WordSubOp, [a, b])
        | getOccString f == "timesWord#" -> Just (OpMulWordHash, TmPrim WordMulOp, [a, b])
        | getOccString f == "plusInt" -> Just (OpBoxedAddInt, TmBinaryWithPrefix (Var f), [a, b])
        | getOccString f == "minusInt" -> Just (OpBoxedSubInt, TmBinaryWithPrefix (Var f), [a, b])
        | getOccString f == "timesInt" -> Just (OpBoxedMulInt, TmBinaryWithPrefix (Var f), [a, b])
        | getOccString f == "plusWord" -> Just (OpBoxedAddWord, TmBinaryWithPrefix (Var f), [a, b])
        | getOccString f == "timesWord" -> Just (OpBoxedMulWord, TmBinaryWithPrefix (Var f), [a, b])
    -- Boxed Num dictionary operations at Int or Word: (+) @Int $d a b
    (Var f, [Type ty, dict, a, b])
        | getOccString f == "+" && isIntTy ty ->
            Just (OpBoxedAddInt, TmBinaryWithPrefix (mkApps (Var f) [Type ty, dict]), [a, b])
        | getOccString f == "-" && isIntTy ty ->
            Just (OpBoxedSubInt, TmBinaryWithPrefix (mkApps (Var f) [Type ty, dict]), [a, b])
        | getOccString f == "*" && isIntTy ty ->
            Just (OpBoxedMulInt, TmBinaryWithPrefix (mkApps (Var f) [Type ty, dict]), [a, b])
        | getOccString f == "+" && isWordTy ty ->
            Just (OpBoxedAddWord, TmBinaryWithPrefix (mkApps (Var f) [Type ty, dict]), [a, b])
        | getOccString f == "*" && isWordTy ty ->
            Just (OpBoxedMulWord, TmBinaryWithPrefix (mkApps (Var f) [Type ty, dict]), [a, b])
    -- Bool not
    (Var f, [a])
        | getOccString f == "not" -> Just (OpNotBool, TmUnary f, [a])
    -- List append: (++) @a xs ys
    (Var f, [Type aTy, xs, ys])
        | getOccString f == "++" ->
            Just (OpAppendList, TmBinaryWithPrefix (App (Var f) (Type aTy)), [xs, ys])
    -- List reverse: reverse @a xs
    (Var f, [Type aTy, xs])
        | getOccString f == "reverse" ->
            Just (OpReverseList, TmBinaryWithPrefix (App (Var f) (Type aTy)), [xs])
    _ -> Nothing

isIntTy :: Type -> Bool
isIntTy ty = case splitTyConApp_maybe (coreFullView ty) of
    Just (tc, []) -> getOccString tc == "Int"
    _ -> False

isWordTy :: Type -> Bool
isWordTy ty = case splitTyConApp_maybe (coreFullView ty) of
    Just (tc, []) -> getOccString tc == "Word"
    _ -> False

{- | Type-preserving list fusion rules on Core expressions:
  * @map id xs => xs@
  * @map f (map g xs) => map (\\x -> f (g x)) xs@
  * @length (map f xs) => length xs@
-}
tryDirectListFusion :: Int -> CoreExpr -> Maybe (CoreExpr, Int)
tryDirectListFusion u0 e = case collectArgs e of
    -- map @a @a (id @a) xs  ==>  xs
    (Var mapId, [Type aTy, Type bTy, fnExpr, xs])
        | getOccString mapId == "map"
        , aTy `eqType` bTy
        , isIdExpr fnExpr ->
            Just (xs, u0)
    -- map @b @c f (map @a @b g xs)  ==>  map @a @c (\x -> f (g x)) xs
    (Var mapId, [Type _bTy, Type cTy, fExpr, inner])
        | getOccString mapId == "map"
        , (Var mapId2, [Type aTy, Type _bTy2, gExpr, xs]) <- collectArgs inner
        , getOccString mapId2 == "map" ->
            let xId = mkSysLocal (fsLit "ae_x") (mkUniqueGrimily (fromIntegral (900000 + u0))) ManyTy aTy
                composed = Lam xId (App fExpr (App gExpr (Var xId)))
             in Just (mkApps (Var mapId) [Type aTy, Type cTy, composed, xs], u0 + 1)
    -- length @[] @b $dFoldable (map @a @b f xs)  ==>  length @[] @a $dFoldable xs
    (Var lenId, [Type tCon, Type _bTy, dict, inner])
        | getOccString lenId == "length"
        , (Var mapId, [Type aTy, Type _bTy2, _fExpr, xs]) <- collectArgs inner
        , getOccString mapId == "map" ->
            Just (mkApps (Var lenId) [Type tCon, Type aTy, dict, xs], u0)
    _ -> Nothing
  where
    isIdExpr fn = case collectArgs fn of
        (Var v, [Type _]) -> getOccString v == "id"
        (Var v, []) -> getOccString v == "id"
        _ -> False

-- ---------------------------------------------------------------------------
-- Eager directional rewrite rules (Cranelift ISLE-style smart constructors)
-- ---------------------------------------------------------------------------

coreRewriteRules :: [CoreOp -> [ValId] -> AEGraph CoreOp CoreLeaf -> Maybe (ValId, AEGraph CoreOp CoreLeaf)]
coreRewriteRules =
    [ ruleConstFoldIntHash
    , ruleConstFoldWordHash
    , ruleConstFoldBoxedInt
    , ruleConstFoldBoxedWord
    , ruleAddZero
    , ruleSubIdentity
    , ruleMulIdentity
    , ruleStrengthReduceMul2
    , ruleDoubleNot
    , ruleAppendNil
    , ruleReverseReverse
    ]

lookupLeafField :: (CoreLeaf -> Maybe a) -> AEGraph CoreOp CoreLeaf -> ValId -> Maybe a
lookupLeafField proj g vid = case aeLookupNode vid g of
    Just (AELeaf lf) -> proj lf
    Just (AEUnion a b) -> case lookupLeafField proj g a of
        Just v -> Just v
        Nothing -> lookupLeafField proj g b
    _ -> Nothing

lookupIntLit :: AEGraph CoreOp CoreLeaf -> ValId -> Maybe Integer
lookupIntLit = lookupLeafField clIntHash

lookupWordLit :: AEGraph CoreOp CoreLeaf -> ValId -> Maybe Integer
lookupWordLit = lookupLeafField clWordHash

lookupBoxedIntLit :: AEGraph CoreOp CoreLeaf -> ValId -> Maybe Integer
lookupBoxedIntLit = lookupLeafField clBoxedInt

lookupBoxedWordLit :: AEGraph CoreOp CoreLeaf -> ValId -> Maybe Integer
lookupBoxedWordLit = lookupLeafField clBoxedWord

lookupIsNil :: AEGraph CoreOp CoreLeaf -> ValId -> Bool
lookupIsNil g vid = case aeLookupNode vid g of
    Just (AELeaf lf) -> clIsNil lf
    Just (AEUnion a b) -> lookupIsNil g a || lookupIsNil g b
    _ -> False

lookupVarKey :: AEGraph CoreOp CoreLeaf -> ValId -> Maybe Word64
lookupVarKey = lookupLeafField clVarKey

samePureVal :: AEGraph CoreOp CoreLeaf -> ValId -> ValId -> Bool
samePureVal g a b
    | a == b = True
    | Just ka <- lookupVarKey g a, Just kb <- lookupVarKey g b = ka == kb
    | Just na <- lookupIntLit g a, Just nb <- lookupIntLit g b = na == nb
    | Just na <- lookupBoxedIntLit g a, Just nb <- lookupBoxedIntLit g b = na == nb
    | otherwise = False

addIntHashLit :: Integer -> AEGraph CoreOp CoreLeaf -> (ValId, AEGraph CoreOp CoreLeaf)
addIntHashLit n =
    addLeaf (CoreLeaf (Lit (LitNumber LitNumInt n)) 1 (Just n) Nothing Nothing Nothing Nothing False)

addWordHashLit :: Integer -> AEGraph CoreOp CoreLeaf -> (ValId, AEGraph CoreOp CoreLeaf)
addWordHashLit n =
    addLeaf (CoreLeaf (Lit (LitNumber LitNumWord n)) 1 Nothing (Just n) Nothing Nothing Nothing False)

addBoxedIntLit :: Integer -> AEGraph CoreOp CoreLeaf -> (ValId, AEGraph CoreOp CoreLeaf)
addBoxedIntLit n =
    let e = mkCoreConApps intDataCon [Lit (LitNumber LitNumInt n)]
     in addLeaf (CoreLeaf e 1 Nothing Nothing (Just n) Nothing Nothing False)

addBoxedWordLit :: Integer -> AEGraph CoreOp CoreLeaf -> (ValId, AEGraph CoreOp CoreLeaf)
addBoxedWordLit n =
    let e = mkCoreConApps wordDataCon [Lit (LitNumber LitNumWord n)]
     in addLeaf (CoreLeaf e 1 Nothing Nothing Nothing (Just n) Nothing False)

ruleConstFoldIntHash :: CoreOp -> [ValId] -> AEGraph CoreOp CoreLeaf -> Maybe (ValId, AEGraph CoreOp CoreLeaf)
ruleConstFoldIntHash op [a, b] g = do
    na <- lookupIntLit g a
    nb <- lookupIntLit g b
    r <- case op of
        OpAddIntHash -> Just (na + nb)
        OpSubIntHash -> Just (na - nb)
        OpMulIntHash -> Just (na * nb)
        _ -> Nothing
    Just (addIntHashLit r g)
ruleConstFoldIntHash _ _ _ = Nothing

ruleConstFoldWordHash :: CoreOp -> [ValId] -> AEGraph CoreOp CoreLeaf -> Maybe (ValId, AEGraph CoreOp CoreLeaf)
ruleConstFoldWordHash op [a, b] g = do
    na <- lookupWordLit g a
    nb <- lookupWordLit g b
    r <- case op of
        OpAddWordHash -> Just (na + nb)
        OpSubWordHash | na >= nb -> Just (na - nb)
        OpMulWordHash -> Just (na * nb)
        _ -> Nothing
    Just (addWordHashLit r g)
ruleConstFoldWordHash _ _ _ = Nothing

ruleConstFoldBoxedInt :: CoreOp -> [ValId] -> AEGraph CoreOp CoreLeaf -> Maybe (ValId, AEGraph CoreOp CoreLeaf)
ruleConstFoldBoxedInt op [a, b] g = do
    na <- lookupBoxedIntLit g a
    nb <- lookupBoxedIntLit g b
    r <- case op of
        OpBoxedAddInt -> Just (na + nb)
        OpBoxedSubInt -> Just (na - nb)
        OpBoxedMulInt -> Just (na * nb)
        _ -> Nothing
    Just (addBoxedIntLit r g)
ruleConstFoldBoxedInt _ _ _ = Nothing

ruleConstFoldBoxedWord :: CoreOp -> [ValId] -> AEGraph CoreOp CoreLeaf -> Maybe (ValId, AEGraph CoreOp CoreLeaf)
ruleConstFoldBoxedWord op [a, b] g = do
    na <- lookupBoxedWordLit g a
    nb <- lookupBoxedWordLit g b
    r <- case op of
        OpBoxedAddWord -> Just (na + nb)
        OpBoxedMulWord -> Just (na * nb)
        _ -> Nothing
    Just (addBoxedWordLit r g)
ruleConstFoldBoxedWord _ _ _ = Nothing

ruleAddZero :: CoreOp -> [ValId] -> AEGraph CoreOp CoreLeaf -> Maybe (ValId, AEGraph CoreOp CoreLeaf)
ruleAddZero OpAddIntHash [a, b] g
    | lookupIntLit g b == Just 0 = Just (a, g)
    | lookupIntLit g a == Just 0 = Just (b, g)
ruleAddZero OpAddWordHash [a, b] g
    | lookupWordLit g b == Just 0 = Just (a, g)
    | lookupWordLit g a == Just 0 = Just (b, g)
ruleAddZero OpBoxedAddInt [a, b] g
    | lookupBoxedIntLit g b == Just 0 = Just (a, g)
    | lookupBoxedIntLit g a == Just 0 = Just (b, g)
ruleAddZero OpBoxedAddWord [a, b] g
    | lookupBoxedWordLit g b == Just 0 = Just (a, g)
    | lookupBoxedWordLit g a == Just 0 = Just (b, g)
ruleAddZero _ _ _ = Nothing

ruleSubIdentity :: CoreOp -> [ValId] -> AEGraph CoreOp CoreLeaf -> Maybe (ValId, AEGraph CoreOp CoreLeaf)
ruleSubIdentity OpSubIntHash [a, b] g
    | lookupIntLit g b == Just 0 = Just (a, g)
    | samePureVal g a b = Just (addIntHashLit 0 g)
ruleSubIdentity OpSubWordHash [a, b] g
    | lookupWordLit g b == Just 0 = Just (a, g)
    | samePureVal g a b = Just (addWordHashLit 0 g)
ruleSubIdentity OpBoxedSubInt [a, b] g
    | lookupBoxedIntLit g b == Just 0 = Just (a, g)
    | samePureVal g a b = Just (addBoxedIntLit 0 g)
ruleSubIdentity _ _ _ = Nothing

ruleMulIdentity :: CoreOp -> [ValId] -> AEGraph CoreOp CoreLeaf -> Maybe (ValId, AEGraph CoreOp CoreLeaf)
ruleMulIdentity OpMulIntHash [a, b] g
    | lookupIntLit g b == Just 1 = Just (a, g)
    | lookupIntLit g a == Just 1 = Just (b, g)
    | lookupIntLit g b == Just 0 = Just (addIntHashLit 0 g)
    | lookupIntLit g a == Just 0 = Just (addIntHashLit 0 g)
ruleMulIdentity OpMulWordHash [a, b] g
    | lookupWordLit g b == Just 1 = Just (a, g)
    | lookupWordLit g a == Just 1 = Just (b, g)
    | lookupWordLit g b == Just 0 = Just (addWordHashLit 0 g)
    | lookupWordLit g a == Just 0 = Just (addWordHashLit 0 g)
ruleMulIdentity OpBoxedMulInt [a, b] g
    | lookupBoxedIntLit g b == Just 1 = Just (a, g)
    | lookupBoxedIntLit g a == Just 1 = Just (b, g)
    | lookupBoxedIntLit g b == Just 0 = Just (addBoxedIntLit 0 g)
    | lookupBoxedIntLit g a == Just 0 = Just (addBoxedIntLit 0 g)
ruleMulIdentity OpBoxedMulWord [a, b] g
    | lookupBoxedWordLit g b == Just 1 = Just (a, g)
    | lookupBoxedWordLit g a == Just 1 = Just (b, g)
    | lookupBoxedWordLit g b == Just 0 = Just (addBoxedWordLit 0 g)
    | lookupBoxedWordLit g a == Just 0 = Just (addBoxedWordLit 0 g)
ruleMulIdentity _ _ _ = Nothing

ruleStrengthReduceMul2 :: CoreOp -> [ValId] -> AEGraph CoreOp CoreLeaf -> Maybe (ValId, AEGraph CoreOp CoreLeaf)
ruleStrengthReduceMul2 OpMulIntHash [a, b] g
    | lookupIntLit g b == Just 2 = Just (addOpWithRules [ruleConstFoldIntHash, ruleAddZero] OpAddIntHash [a, a] g)
    | lookupIntLit g a == Just 2 = Just (addOpWithRules [ruleConstFoldIntHash, ruleAddZero] OpAddIntHash [b, b] g)
ruleStrengthReduceMul2 OpMulWordHash [a, b] g
    | lookupWordLit g b == Just 2 = Just (addOpWithRules [ruleConstFoldWordHash, ruleAddZero] OpAddWordHash [a, a] g)
    | lookupWordLit g a == Just 2 = Just (addOpWithRules [ruleConstFoldWordHash, ruleAddZero] OpAddWordHash [b, b] g)
ruleStrengthReduceMul2 _ _ _ = Nothing

ruleDoubleNot :: CoreOp -> [ValId] -> AEGraph CoreOp CoreLeaf -> Maybe (ValId, AEGraph CoreOp CoreLeaf)
ruleDoubleNot OpNotBool [a] g = findInner OpNotBool a g
ruleDoubleNot _ _ _ = Nothing

ruleAppendNil :: CoreOp -> [ValId] -> AEGraph CoreOp CoreLeaf -> Maybe (ValId, AEGraph CoreOp CoreLeaf)
ruleAppendNil OpAppendList [a, b] g
    | lookupIsNil g b = Just (a, g)
    | lookupIsNil g a = Just (b, g)
ruleAppendNil _ _ _ = Nothing

ruleReverseReverse :: CoreOp -> [ValId] -> AEGraph CoreOp CoreLeaf -> Maybe (ValId, AEGraph CoreOp CoreLeaf)
ruleReverseReverse OpReverseList [a] g = findInner OpReverseList a g
ruleReverseReverse _ _ _ = Nothing

findInner :: CoreOp -> ValId -> AEGraph CoreOp CoreLeaf -> Maybe (ValId, AEGraph CoreOp CoreLeaf)
findInner targetOp vid g = case aeLookupNode vid g of
    Just (AEOp op [inner]) | op == targetOp -> Just (inner, g)
    Just (AEUnion x y) -> case findInner targetOp x g of
        Just hit -> Just hit
        Nothing -> findInner targetOp y g
    _ -> Nothing
