-- | This runs after the PureScript gets converted to Erlang. It handles several
-- | aspects to produce better Erlang. It optimizes pattern matching in two passes
-- | and it calls `Scoping` (one pass, twice) to convert the PureScript-y variable
-- | scoping into Erlang variable scoping (where variables can leak out of cases).
-- |
-- | The two passes here:
-- |   - `optimizePatternDemand` analyzes demand for fields of variables and
-- |     inserts patterns to take advantage of that. It also hoists global pure
-- |     calls and turns `if`s into `case`s.
-- |   - `optimizePatternRewrite` inlines those added patterns, so variables
-- |     are referenced directly. It also does beta-reduction of simple
-- |     functions directly applied to their arguments and hoists arguments
-- |     to macros (since macros are fussy).
module PureScript.Backend.Erl.Convert.After where

import Prelude

import Control.Alt ((<|>))
import Control.Alternative (guard)
import Control.Apply (lift2)
import Control.Bind (bindFlipped)
import Control.Monad.Writer (WriterT(..), censor, runWriterT, tell)
import Control.Plus (empty)
import Data.Array as Array
import Data.Array.NonEmpty (NonEmptyArray)
import Data.Array.NonEmpty as NEA
import Data.Bifunctor (lmap)
import Data.Bitraversable (bitraverse)
import Data.FoldableWithIndex (foldMapWithIndex)
import Data.Functor.Compose (Compose(..))
import Data.FunctorWithIndex (mapWithIndex)
import Data.Identity (Identity(..))
import Data.Map (Map, SemigroupMap(..))
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Maybe.First (First(..))
import Data.Monoid.Additive (Additive(..))
import Data.Monoid.Disj (Disj(..))
import Data.Monoid.Endo (Endo(..))
import Data.Monoid.Multiplicative (Multiplicative(..))
import Data.Newtype (over, unwrap)
import Data.String as String
import Data.Traversable (class Foldable, class Traversable, foldMap, foldl, foldr, for, mapAccumL, sequence, sum, traverse)
import Data.Tuple (Tuple(..), fst, snd)
import Partial.Unsafe (unsafeCrashWith)
import Prim.Coerce (class Coercible)
import PureScript.Backend.Erl.Calling (GlobalErl(..), applyCall, callErl)
import PureScript.Backend.Erl.Convert.Scoping (renameRoot)
import PureScript.Backend.Erl.Syntax (Accessor(..), Accessors, CaseClause(..), ErlDefinition(..), ErlExpr(..), ErlPattern, FunHead(..), Guard(..), IfClause(..), Visit(..), access, self, shortCircuits)
import PureScript.Backend.Erl.Syntax as S
import Safe.Coerce (coerce)
import Unsafe.Coerce (unsafeCoerce)

-- Demand analysis for variables, nested through records and ADTs.
data Demand
  = Unreachable
  | NoDemand
  -- A basic count of demand
  | Demand Int
  -- The demand for the gestalt specifically
  -- If we know the constructor, tagname and arity
  -- And then a map of demand for each field (indexed by ??)
  | DemandADT Int (Maybe (Tuple String Int)) (Map Int Demand)
  -- The demand for the gestalt specifically
  -- Map of demand for each field
  | DemandRecord Int (Map String Demand)

-- | `add` handles combining demands across cases, `mul` handles combining
-- | demands through sequential code
-- |
-- | Related to the tropical semiring (max, +)
instance semiringDemand :: Semiring Demand where
  zero = Unreachable
  one = NoDemand

  add Unreachable d = d
  add d Unreachable = d
  add NoDemand _ = NoDemand
  add _ NoDemand = NoDemand
  add (Demand u1) (Demand u2) = Demand (max u1 u2)
  add (Demand u1) (DemandADT u2 _ _) = Demand (max u1 u2)
  add (DemandADT u1 _ _) (Demand u2) = Demand (max u1 u2)
  add (Demand u1) (DemandRecord u2 _) = Demand (max u1 u2)
  add (DemandRecord u1 _) (Demand u2) = Demand (max u1 u2)
  add (DemandADT u1 l1 d1) (DemandADT u2 l2 d2)
    -- We only take them if they agree on what constructor
    | Just l <- agreed l1 l2 =
    DemandADT (max u1 u2) l (Map.intersectionWith add d1 d2)
  add (DemandRecord u1 d1) (DemandRecord u2 d2) =
    DemandRecord (max u1 u2) (Map.intersectionWith add d1 d2)
  add _ _ = NoDemand

  mul NoDemand d = d
  mul d NoDemand = d
  mul Unreachable _ = Unreachable
  mul _ Unreachable = Unreachable
  mul (Demand u1) (Demand u2) = Demand (u1 + u2)
  mul (Demand u1) (DemandADT u2 l d) = DemandADT (u1 + u2) l d
  mul (DemandADT u1 l d) (Demand u2) = DemandADT (u1 + u2) l d
  mul (Demand u1) (DemandRecord u2 d) = DemandRecord (u1 + u2) d
  mul (DemandRecord u1 d) (Demand u2) = DemandRecord (u1 + u2) d
  mul (DemandADT u1 l1 d1) (DemandADT u2 l2 d2)
    -- We're in trouble if they disagree on the constructor; but if only one
    -- of them knows, that is fine
    | Just l <- common l1 l2 =
    DemandADT (u1 + u2) l (Map.unionWith mul d1 d2)
  mul (DemandRecord u1 d1) (DemandRecord u2 d2) =
    DemandRecord (u1 + u2) (Map.unionWith mul d1 d2)
  mul _ _ = Unreachable

agreed :: forall a. Eq a => Maybe a -> Maybe a -> Maybe (Maybe a)
agreed (Just a) (Just b) | a == b = Just (Just a)
agreed Nothing Nothing = Just Nothing
agreed _ _ = Nothing

common :: forall a. Eq a => Maybe a -> Maybe a -> Maybe (Maybe a)
common (Just a) (Just b) | a /= b = Nothing
common a b = Just (a <|> b)

-- | We keep track of demands for pure Erlang functions and each local variable.
data Demands
  = Demands (Map GlobalErl Demand) (Map String Demand)
  | NullAndVoid

-- | Lookup demand of a variable.
demandOf :: forall d. Coercible d Demands => String -> d -> Maybe Demand
demandOf n = coerce case _ of
  Demands _ m -> Map.lookup n m
  NullAndVoid -> Nothing

-- | Type synonym for tracking demand through a single branch of control flow.
type MDemands = Multiplicative Demands
-- | Type synonym for tracking demand through separate cases.
type ADemands = Additive Demands

instance semiringDemands :: Semiring Demands where
  zero = NullAndVoid
  one = Demands Map.empty Map.empty

  add (Demands g1 d1) (Demands g2 d2) = Demands
    -- Add demands for variables across cases, and `NoDemand` for variables
    -- missing in one case.
    (Map.union (lift2 add g1 g2) (NoDemand <$ (g1 <|> g2)))
    (Map.union (lift2 add d1 d2) (NoDemand <$ (d1 <|> d2)))
  add d@(Demands _ _) NullAndVoid = d
  add NullAndVoid d@(Demands _ _) = d
  add NullAndVoid NullAndVoid = NullAndVoid
  mul (Demands g1 d1) (Demands g2 d2) = Demands
    (Map.unionWith mul g1 g2)
    (Map.unionWith mul d1 d2)
  mul _ _ = NullAndVoid

-- | Run optimizations on `ErlDefinition`.
optimizePatternsDecl :: ErlDefinition -> ErlDefinition
-- TODO this is really ugly
optimizePatternsDecl (FunctionDefinition name args (S.Macro "MEMOIZE_AS" (Just keyExpr))) | [ key, metadata, expr ] <- NEA.toArray keyExpr =
  case optimizePatternsDecl (FunctionDefinition name args expr) of
    FunctionDefinition _ args' expr' ->
      FunctionDefinition name args' (S.Macro "MEMOIZE_AS" (Just (NEA.cons' key [ metadata, expr' ])))
optimizePatternsDecl (FunctionDefinition name args expr) =
  -- Run it as a function definition.
  case optimizePatterns (S.Fun Nothing [ Tuple (FunHead args Nothing) expr ]) of
    S.Fun Nothing [ Tuple (FunHead args' Nothing) expr' ] ->
      FunctionDefinition name args' expr'
    _ -> unsafeCrashWith "Did not rewrite to function of right shape in optimizePatternsDecl"

-- | Optimize the Erlang: optimize patterns in two passes and do renaming.
optimizePatterns :: ErlExpr -> ErlExpr
optimizePatterns = identity
    >>> optimizePatternDemand
    >>> flip runWriterT mempty
    >>> (\(Tuple e _) -> optimizePatternRewrite e mempty)
    >>> fuseScrutinees
    >>> renameRoot
    -- Run it twice since otherwise there are gaps in the chosen numbered
    -- variables from variables that did not end up being necessary
    >>> renameRoot
    >>> pruneAssignedPatterns
    >>> legaliseIfGuards

-- | An `if` guard must be a guard expression, and the passes above can leave
-- | one that is not: a read they name inside a short-circuit (`andalso begin
-- | V = ..., ?IS_KNOWN_TAG(t, 0, V) end`), which erlc rejects as an illegal
-- | guard. From the first such clause on, the `if` becomes a `case` on the
-- | condition, which is how the converter writes any condition that is not a
-- | guard.
legaliseIfGuards :: ErlExpr -> ErlExpr
legaliseIfGuards = go
  where
  go e = case mapChildExprs go e of
    S.If clauses -> legalise (NEA.toArray clauses)
    e' -> e'
  legalise cs = do
    let { init, rest } = Array.span (\(IfClause (Guard g) _) -> S.guardExpr g) cs
    case Array.uncons rest of
      Nothing -> case init of
        [ IfClause (Guard (S.Literal (S.Atom "true"))) body ] -> body
        _ -> maybe ifClause S.If (NEA.fromArray init)
      Just { head: IfClause (Guard g) body, tail } -> do
        let
          asCase = S.Case g $ NEA.cons'
            (CaseClause (S.MatchLiteral (S.Atom "true")) Nothing body)
            [ CaseClause S.Discard Nothing (legalise tail) ]
        case NEA.fromArray init of
          Nothing -> asCase
          Just init' -> S.If (NEA.snoc init' (IfClause (Guard (S.Literal (S.Atom "true"))) asCase))
  -- what an `if` with no true guard does
  ifClause = S.callGlobal "erlang" "error" [ S.Literal (S.Atom "if_clause") ]

opd :: ErlExpr -> W ErlExpr
opd e = optimizePatternDemand e
opds :: forall f. Traversable f => f ErlExpr -> W (f ErlExpr)
opds es = traverse opd es
opdss :: forall f g. Traversable f => Traversable g => f (g ErlExpr) -> W (f (g ErlExpr))
opdss ess = traverse (traverse opd) ess
opdg :: Maybe Guard -> W (Maybe Guard)
opdg mg = traverse (coerce opd) mg

-- | Use demand analysis to supplement patterns.
choosePattern :: MDemands -> ErlPattern -> ErlPattern
choosePattern (Multiplicative (Demands _ m)) = case _ of
  S.BindVar v | Just d <- Map.lookup v m -> do
    v `andMatch` flatPat (makePatterns v NoDemand d)
  p -> p
choosePattern _ = identity

flatPat :: Array (Tuple ErlPattern ErlExpr) -> ErlPattern
flatPat [Tuple pat _] = pat
flatPat _ = S.Discard

-- | Optimized `MatchBoth` / `BindVar`
andMatch :: String -> ErlPattern -> ErlPattern
andMatch v S.Discard = S.BindVar v
andMatch v pat = S.MatchBoth v pat

-- | Analyze demand to add patterns.
-- |
-- | Note that this invents strange variable names that are almost surely
-- | not valid Erlang, so it does really need to be followed by `renameRoot`
-- | at some point.
makePatternsFrom :: String -> Tuple String Accessors -> Demand -> Demand -> Array (Tuple ErlPattern ErlExpr)
makePatternsFrom _ _ _ (DemandRecord _ fields) | Map.isEmpty fields = []
makePatternsFrom v (Tuple v0 acsrs) (DemandRecord _ prev) (DemandRecord _ fields) =
  Map.toUnfoldable fields # Array.mapMaybe Just # foldMapWithIndex \i (Tuple k demand) -> do
    -- Sorry
    let v' = v <> "@@" <> String.replaceAll (String.Pattern "@@") (String.Replacement "@@@") k
    -- let v' = v <> "@@" <> show (i + 1 + Map.size prev)
    makePatternsFrom v' (Tuple v0 (acsrs <> [AcsKey k])) (fromMaybe NoDemand $ Map.lookup k prev) demand
makePatternsFrom v (Tuple v0 acsrs) prev (DemandRecord _ fields) =
  pure $ flip Tuple (S.Var v0 acsrs) $ S.MatchMap $
    Map.toUnfoldable fields # mapWithIndex \i (Tuple k demand) -> do
      -- Sorry
      let v' = v <> "@@" <> String.replaceAll (String.Pattern "@@") (String.Replacement "@@@") k
      -- let v' = v <> "@@" <> show i
      Tuple k (andMatch v' (flatPat (makePatternsFrom v' (Tuple v0 (acsrs <> [AcsKey k])) NoDemand demand)))
makePatternsFrom _ _ _ (DemandADT _ (Just (Tuple _ 0)) _) = []
makePatternsFrom v (Tuple v0 acsrs) (DemandADT _ (Just t1) prev) (DemandADT _ (Just t2@(Tuple tag arity)) fields)
  | t1 == t2 =
    Array.replicate arity unit # foldMapWithIndex \i _ ->
      Map.lookup (i+2) fields # foldMap \demand -> do
        let v' = v <> "@@" <> show i
        makePatternsFrom v' (Tuple v0 (acsrs <> [AcsElement (i+2)])) (fromMaybe NoDemand $ Map.lookup (i+2) prev) demand
makePatternsFrom v (Tuple v0 acsrs) prev (DemandADT _ (Just (Tuple tag arity)) fields) =
  pure $ flip Tuple (S.Var v0 acsrs) $ S.MatchTuple $
    [S.MatchLiteral (S.Atom tag)] <> do
      Array.replicate arity unit # mapWithIndex \i _ -> case Map.lookup (i+2) fields of
        Nothing -> S.Discard
        Just demand -> do
          let v' = v <> "@@" <> show i
          andMatch v' (flatPat (makePatternsFrom v' (Tuple v0 (acsrs <> [AcsElement (i+2)])) NoDemand demand))
makePatternsFrom _ _ _ _ = []

makePatterns :: String -> Demand -> Demand -> Array (Tuple ErlPattern ErlExpr)
makePatterns v = makePatternsFrom v (Tuple v self)

demandAccessors :: Accessors -> Demand
demandAccessors = demandAccessors' <@> Demand 1

-- | Embed demand through an accessor.
demandAccessors' :: Accessors -> Demand -> Demand
demandAccessors' =
  flip $ foldr $
    flip case _, _ of
      -- Remember that the first field is the demand on the variable
      -- specifically, so it is zero here
      d, AcsElement idx -> DemandADT 0 Nothing $ Map.singleton idx d
      d, AcsKey key -> DemandRecord 0 $ Map.singleton key d
      -- We do not optimize the other accessors, so they revert to plain
      -- `Demand`
      d, _ -> Demand $ allDemand d

-- | Count up all the demand (on accessors too).
allDemand :: Demand -> Int
allDemand (Demand i) = i
allDemand (DemandADT i _ ds) = i + sum (allDemand <$> ds)
allDemand (DemandRecord i ds) = i + sum (allDemand <$> ds)
allDemand NoDemand = 0
allDemand Unreachable = 0

-- | The immediate demand on the variable, not its children.
selfDemand :: Demand -> Int
selfDemand (Demand i) = i
selfDemand (DemandADT i _ _) = i
selfDemand (DemandRecord i _) = i
selfDemand NoDemand = 0
selfDemand Unreachable = 0

-- | The transitive demand on the variable's children, not itself.
childDemand :: Demand -> Int
childDemand = allDemand - selfDemand

-- | Unused but nice for debugging.
justDemands :: MDemands -> MDemands
justDemands = over Multiplicative case _ of
  NullAndVoid -> NullAndVoid
  Demands g m -> Demands g $ m <#> allDemand >>> Demand

addedDemands :: MDemands -> MDemands -> Array (Tuple ErlPattern ErlExpr)
addedDemands (Multiplicative (Demands _ d1)) (Multiplicative (Demands _ d2)) =
  bindFlipped (\(Tuple v f) -> f v >>= addBinding) $ Map.toUnfoldable $ lift2 addedDemand d1 d2
  where
  -- Really this should look at the demand of the stuff getting added to the
  -- pattern ...
  -- addedDemand _ d _ | childDemand d < 2 = empty
  addedDemand _ NoDemand _ = empty
  addedDemand _ (Demand _) _ = empty
  addedDemand prev next v = makePatterns v prev next

  addBinding (Tuple pat expr) = case pat of
    S.Discard -> empty
    S.BindVar _ -> empty
    S.MatchBoth _ S.Discard -> empty
    S.MatchBoth _ (S.BindVar _) -> empty
    _ -> pure $ Tuple pat expr
addedDemands _ _ = []

addedGlobalDemands :: MDemands -> MDemands -> Array (Tuple ErlPattern ErlExpr)
addedGlobalDemands (Multiplicative (Demands g1 _)) (Multiplicative (Demands g2 _)) =
  Array.fromFoldable $ Map.mapMaybeWithKey (#) $ lift2 addedDemand g1 g2
  where
  addedDemand (Demand prev) (Demand next) k | next > 1 =
    Just $ Tuple (S.BindVar $ "V@@@" <> show (unwrap k)) $
      applyCall unit k (callErl [])
  addedDemand _ _ _ = Nothing
addedGlobalDemands _ _ = []

optimizeDemands :: MDemands -> Tuple MDemands ErlExpr -> ErlExpr
optimizeDemands agg (Tuple this e) =
  case addedDemands agg this <> addedGlobalDemands agg this of
    [] -> e
    asgns -> Assignments (Array.reverse asgns) e

-- | Handle control flow of separate branches.
alts ::
  forall f a b.
    Traversable f =>
  f a ->
  (a -> W (Tuple (Array ErlPattern) (MDemands -> MDemands -> b))) ->
  W (f b)
alts cases mapper = WriterT \r -> do
  let
    Tuple d cases' = coerce $ for cases $
      mapper >>> case _ of
        WriterT f -> case f r of
          Tuple (Tuple pats a) d ->
            Tuple (coerce (removePats pats d) :: ADemands) (a d)
  Tuple (cases' <@> d) d

removePats :: Array ErlPattern -> MDemands -> MDemands
removePats pats (Multiplicative (Demands g m)) = Multiplicative $ Demands g $
  foldr (Map.delete) m (pats >>= names)
removePats _ (Multiplicative NullAndVoid) = Multiplicative NullAndVoid

names :: ErlPattern -> Array String
names S.Discard = mempty
names (S.MatchLiteral _) = mempty
names (S.BindVar name) = [name]
names (S.MatchBoth name pat) = [name] <> names pat
names (S.MatchMap pats) = foldMap (names <<< snd) pats
names (S.MatchTuple pats) = foldMap names pats
names (S.MatchList pats mpat) = foldMap names pats <> foldMap names mpat

spyDemands :: MDemands -> Array (Array GlobalErl)
spyDemands (Multiplicative (Demands ds _)) =
  Map.toUnfoldable ds <#> \(Tuple a b) -> [a, unsafeCoerce b]
spyDemands _ = []

knownByMatching :: ErlExpr -> ErlPattern -> MDemands
knownByMatching expr (S.MatchLiteral (S.Atom "true")) =
  knownFrom expr
knownByMatching _ _ = mempty

-- | One of the key pieces: we need to listen to `?IS_KNOWN_TAG` to determine
-- | what constructor applies to each branch. This is recorded as a `Demand`.
knownFrom :: ErlExpr -> MDemands
knownFrom (S.BinOp S.AndAlso e1 e2) = knownFrom e1 <> knownFrom e2
knownFrom (S.Macro "IS_KNOWN_TAG" (Just args))
  | [S.Literal (S.Atom tag), S.Literal (S.Integer arity), S.Var name acsrs] <- NEA.toArray args =
    Multiplicative $ Demands Map.empty $ Map.singleton name $ demandAccessors' acsrs $ DemandADT 1 (Just (Tuple tag arity)) Map.empty
knownFrom _ = mempty

-- | Constrain information that can leak through function scopes. We allow only
-- | global pure functions to be optimized through this (except if the function
-- | always throws an error, as indicated by `NullAndVoid`).
scoped :: forall a. W a -> W a
scoped = censor $ over Multiplicative case _ of
  NullAndVoid -> Demands Map.empty Map.empty
  Demands _ d -> Demands Map.empty (irrefutable <$> d)

-- | Demand that escapes a function boundary must not carry constructor
-- | refinements. A `Fun` is *defined* unconditionally but may only ever be
-- | *called* under the branch conditions that established the refinement —
-- | e.g. a fallthrough continuation for a pattern-guarded clause, whose body
-- | checks `?IS_KNOWN_TAG(just, ...)` with an unreachable `error({fail, _})`
-- | sibling, so the `{just, _}` refinement survives `alts`' additive combine
-- | (soundly: IF the body runs, the tag holds). Multiplying that demand into
-- | the definition site turns the conditional fact into an unconditional one,
-- | and `choosePattern` then stamps a refutable `{just, _}` into an enclosing
-- | pattern — in the worst case a function head, making the source function's
-- | `Nothing` clauses unreachable (live paths die with function_clause; this
-- | broke Avp.Spectrum.Video.Processor.processInput in norsk, 2026-07-30).
-- |
-- | Record/field demand may leak: map patterns over well-typed inputs are
-- | irrefutable, so they only add correct destructuring. So strip just the
-- | ADT constructor tags, recursively.
irrefutable :: Demand -> Demand
irrefutable (DemandADT n _ fields) = DemandADT n Nothing (irrefutable <$> fields)
irrefutable (DemandRecord n fields) = DemandRecord n (irrefutable <$> fields)
irrefutable d = d

mightNotRun :: forall a. W a -> W a
mightNotRun = censor $ over Multiplicative $ add one

-- | This is almost `StateT`. We pass demand information downwards mostly
-- | because of `knownFrom`, which is annoying, but maybe is the right choice
-- | anyways. (Can this be made one pass then?) Then the completed demand
-- | analysis is written out.
type W = WriterT MDemands ((->) MDemands)

withKnown :: forall a. MDemands -> W a -> W (Tuple MDemands a)
withKnown x (WriterT f) = WriterT \r -> case f (x <> r) of
  Tuple a y -> Tuple (Tuple y a) y

-- | This analyzes demand (via Reader+Writer) and uses that information to
-- | insert patterns to short-cut that demand.
optimizePatternDemand :: ErlExpr -> W ErlExpr
optimizePatternDemand = case _ of
  S.Assignments asgns ret -> WriterT \r -> do
    let Tuple asgns' ds = runWriterT (opdss asgns) r
    let Tuple ret' d = runWriterT (opd ret) r
    let d' = ds <> d
    -- NOTE: this shorthand only works if the names assigned in this block are
    -- distinct
    flip Tuple (removePats (map fst asgns) d') $ S.Assignments (lmap (choosePattern d') <$> asgns') ret'
  S.Fun name cases -> scoped do
    cases' <- alts cases \(Tuple (FunHead pats mg) e) -> do
      mg' <- opdg mg
      let k = foldMap knownFrom (coerce <$> mg)
      e' <- withKnown k (opd e)
      pure $ Tuple pats \d ds -> Tuple
        (FunHead (choosePattern d <$> pats) mg')
        (optimizeDemands ds e')
    pure $ S.Fun name cases'
  S.Case expr cases | Just e <- caseOfBool expr cases -> opd e
  S.Case expr cases -> do
    expr' <- opd expr
    case caseOfLiteral expr' cases of
      Just e -> opd e
      Nothing -> do
        cases' <- alts cases \(CaseClause pat mg e) -> do
          mg' <- opdg mg
          let k = knownByMatching expr pat <> foldMap knownFrom (coerce <$> mg)
          e' <- withKnown k (opd e)
          pure $ Tuple [pat] \d ds -> CaseClause
            (choosePattern d pat)
            mg'
            (optimizeDemands ds e')
        pure $ S.Case expr' cases'
  S.If cases -> WriterT \r ->
    runWriterT (maybe (opdIf cases) opd (pruneKnownIf r cases)) r
  e@(S.Var name acsrs) -> WriterT \r -> do
    let
      d = Multiplicative $ Demands Map.empty $ Map.singleton name $
        demandAccessors acsrs * fromMaybe one (demandOf name r)
    Tuple e d

  -- - Failures, where we discard demands
  s@(S.FunCall (Just (S.Literal (S.Atom "erlang"))) (S.Literal (S.Atom "error"))
    [S.Tupled [ S.Literal (S.Atom "fail"), S.Literal (S.String _i) ]]) ->
    WriterT \_ -> flip Tuple (Multiplicative NullAndVoid) s
  -- s@(S.FunCall (Just (S.Literal (S.Atom "erlang"))) (S.Literal (S.Atom "throw")) [_]) ->
  --   Tuple (Multiplicative NullAndVoid) s
  -- s@(S.FunCall (Just (S.Literal (S.Atom "erlang"))) (S.Literal (S.Atom "error")) [_]) ->
  --   Tuple (Multiplicative NullAndVoid) s
  -- s@(S.FunCall (Just (S.Literal (S.Atom "erlang"))) (S.Literal (S.Atom "exit")) [_]) ->
  --   Tuple (Multiplicative NullAndVoid) s

  s | Just global <- globalThunk s ->
    s <$ tell do
      Multiplicative $ Demands (Map.singleton global (Demand 1)) Map.empty

  e@(S.Literal _) -> pure e
  S.List es -> S.List <$> opds es
  S.ListCons es e -> S.ListCons <$> opds es <*> opd e
  S.Tupled es -> S.Tupled <$> opds es
  S.Map kvs -> S.Map <$> traverse (bitraverse opd opd) kvs
  S.MapUpdate e kvs -> S.MapUpdate <$> opd e <*> traverse (bitraverse opd opd) kvs
  S.Record kvs -> S.Record <$> coerce (opds (Compose kvs))
  S.RecordUpdate e kvs -> S.RecordUpdate <$> opd e <*> opdss kvs
  S.FunCall me e es -> S.FunCall <$> opds me <*> opd e <*> opds es
  S.FunName me e arity -> S.FunName <$> opds me <*> opd e <@> arity
  S.Macro name (Just args) | "MEMOIZE_AS" <- name ->
    pure $ S.Macro name $ Just $ (fst <<< flip runWriterT mempty <<< opd) <$> args
  S.Macro name margs -> S.Macro name <$> opdss margs
  S.BinOp op e1 e2 | shortCircuits op ->
    S.BinOp op <$> opd e1 <*> mightNotRun (opd e2)
  S.BinOp op e1 e2 -> S.BinOp op <$> opd e1 <*> opd e2
  S.UnaryOp op e -> S.UnaryOp op <$> opd e
  S.BinaryAppend e1 e2 -> S.BinaryAppend <$> opd e1 <*> opd e2

opdIf :: NonEmptyArray IfClause -> W ErlExpr
opdIf cases = do
  -- The first guard always runs, so the record fields it reads are demand on
  -- the record: they join the pattern at the record's binding site, one map
  -- match there instead of an `erlang:map_get` per read. Record fields only:
  -- a well-typed record always has them, whereas an element read in a guard
  -- may rely on the guard failing quietly for another constructor, and a
  -- pattern would crash instead.
  void $ censor recordDemandsOnly $ opd $ (\(IfClause (Guard cond) _) -> cond) (NEA.head cases)
  cases' <- alts cases \(IfClause cond e) -> do
    cond' <- coerce opd cond
    let k = knownFrom (coerce cond)
    e' <- withKnown k (opd e)
    pure $ Tuple [] \_d ds -> IfClause cond' (optimizeDemands ds e')
  pure $ S.If cases'

-- | Keep only demand on record fields: element (ADT) demand becomes plain
-- | demand on the value, and global calls are dropped.
recordDemandsOnly :: MDemands -> MDemands
recordDemandsOnly = over Multiplicative case _ of
  NullAndVoid -> NullAndVoid
  Demands _ m -> Demands Map.empty (recordOnly <$> m)
  where
  recordOnly = case _ of
    DemandRecord i fields -> DemandRecord i (recordOnly <$> fields)
    DemandADT i _ _ -> Demand (max 1 i)
    d -> d

--------------------------------------------------------------------------------
-- Known-constructor simplification                                           --
--------------------------------------------------------------------------------

-- | backend-optimizer distributes accessors and primops over a `Branch`
-- | (case-of-case), so a value inlined from a function that pattern matches
-- | an ADT reaches us as one `if`/`case` over the scrutinee per use site, with
-- | an arm per constructor. Where such a use sits under a condition that has
-- | already fixed the scrutinee's constructor, every other arm is dead - and
-- | ill-typed, since its projection belongs to a different constructor: a
-- | `Left` arm consuming `Right`'s record as a binary, say, which is a syntax
-- | error once the binary construction is distributed into it
-- | (id3as/purescript-backend-erl#1).
-- |
-- | The demand pass already threads the constructor facts established by
-- | enclosing `?IS_KNOWN_TAG` guards down the tree (`withKnown`), so it is the
-- | place to decide those arms, and doing it here also keeps the dead arms'
-- | demands out of the analysis. Three rewrites cooperate:
-- |
-- |   - `caseOfBool`: `case <branches to true/false> of true -> A; _ -> B`
-- |     (the converter's encoding of a non-guard condition) becomes the
-- |     branches selecting A or B directly, which exposes their guards;
-- |   - `pruneKnownIf`: `if` clauses whose guard the known constructors refute
-- |     are dropped, and the chain is cut at the first guard they establish;
-- |   - `caseOfLiteral`: a `case` whose scrutinee collapsed to a literal takes
-- |     the clause that matches it.

-- | The constructor (tag and arity) an enclosing guard established for a
-- | variable, or for a field reached from it through the given accessors.
knownTagOf :: String -> Accessors -> MDemands -> Maybe (Tuple String Int)
knownTagOf name acsrs (Multiplicative (Demands _ m)) = Map.lookup name m >>= go acsrs
  where
  go acs d = case Array.uncons acs, d of
    Nothing, DemandADT _ tag _ -> tag
    Just { head: AcsElement i, tail }, DemandADT _ _ fields -> Map.lookup i fields >>= go tail
    Just { head: AcsKey k, tail }, DemandRecord _ fields -> Map.lookup k fields >>= go tail
    _, _ -> Nothing
knownTagOf _ _ _ = Nothing

-- | Decide a guard from the known constructors, where they suffice to.
decideGuard :: MDemands -> ErlExpr -> Maybe Boolean
decideGuard known = go
  where
  go = case _ of
    S.Literal (S.Atom "true") -> Just true
    S.Literal (S.Atom "false") -> Just false
    S.Macro "IS_KNOWN_TAG" (Just args)
      | [ S.Literal (S.Atom tag), S.Literal (S.Integer arity), S.Var name acsrs ] <- NEA.toArray args ->
          knownTagOf name acsrs known <#> eq (Tuple tag arity)
    S.BinOp S.AndAlso a b -> case go a, go b of
      Just false, _ -> Just false
      _, Just false -> Just false
      Just true, Just true -> Just true
      _, _ -> Nothing
    S.BinOp S.OrElse a b -> case go a, go b of
      Just true, _ -> Just true
      _, Just true -> Just true
      Just false, Just false -> Just false
      _, _ -> Nothing
    S.UnaryOp S.Not a -> not <$> go a
    _ -> Nothing

-- | Drop `if` clauses the known constructors refute, and cut the chain at the
-- | first clause they establish (which then collapses to its body when it
-- | comes first). `Nothing` when nothing was decided, so the caller falls
-- | through to the ordinary handling instead of looping.
pruneKnownIf :: MDemands -> NonEmptyArray IfClause -> Maybe ErlExpr
pruneKnownIf known clauses = do
  let { acc, changed } = foldl step { acc: [], changed: false, done: false } clauses
  guard changed
  acc' <- NEA.fromArray acc
  pure case NEA.head acc' of
    IfClause (Guard (S.Literal (S.Atom "true"))) body | NEA.length acc' == 1 -> body
    _ -> S.If acc'
  where
  step st@{ done: true } _ = st
  step { acc, changed } c@(IfClause (Guard cond) body) = case decideGuard known cond of
    Just false -> { acc, changed: true, done: false }
    Just true ->
      { acc: Array.snoc acc (IfClause (Guard (S.Literal (S.Atom "true"))) body)
      , changed: changed || cond /= S.Literal (S.Atom "true")
      , done: true
      }
    Nothing -> { acc: Array.snoc acc c, changed, done: false }

-- | `case <branches to booleans> of true -> A; _ -> B` - how the converter
-- | encodes a condition that is not a guard expression, here a constructor
-- | test that backend-optimizer distributed over a `Branch` - becomes the
-- | branches selecting A or B directly. Arms that only fail stay as they are.
-- | A and B each move into at most one arm, so no code is duplicated.
caseOfBool :: ErlExpr -> NonEmptyArray CaseClause -> Maybe ErlExpr
caseOfBool scrut clauses = do
  Tuple onTrue onFalse <- boolClauses
  let
    select e = case e of
      S.Literal (S.Atom "true") -> Just onTrue
      S.Literal (S.Atom "false") -> Just onFalse
      _ | isFailure e -> Just e
      _ -> Nothing
    atMostOnce arms lit = Array.length (NEA.filter (eq (S.Literal (S.Atom lit))) arms) <= 1
    distinct arms = atMostOnce arms "true" && atMostOnce arms "false"
  case scrut of
    S.If conds -> do
      guard $ distinct $ conds <#> \(IfClause _ e) -> e
      S.If <$> for conds \(IfClause g e) -> IfClause g <$> select e
    S.Case inner innerClauses -> do
      guard $ distinct $ innerClauses <#> \(CaseClause _ _ e) -> e
      S.Case inner <$> for innerClauses \(CaseClause p mg e) -> CaseClause p mg <$> select e
    _ -> Nothing
  where
  boolClauses = case NEA.toArray clauses of
    [ CaseClause (S.MatchLiteral (S.Atom "true")) Nothing a, CaseClause other Nothing b ]
      | other == S.Discard || other == S.MatchLiteral (S.Atom "false") -> Just (Tuple a b)
    [ CaseClause (S.MatchLiteral (S.Atom "false")) Nothing b, CaseClause other Nothing a ]
      | other == S.Discard || other == S.MatchLiteral (S.Atom "true") -> Just (Tuple a b)
    _ -> Nothing

-- | A `case` whose scrutinee is a literal (an `if` collapsed above it,
-- | typically) takes the first clause that matches it. Stops at a guarded
-- | clause that could match, since the guard is not decided here.
caseOfLiteral :: ErlExpr -> NonEmptyArray CaseClause -> Maybe ErlExpr
caseOfLiteral scrut@(S.Literal lit) clauses = go (NEA.toArray clauses)
  where
  go cs = do
    { head: CaseClause pat mg body, tail } <- Array.uncons cs
    let
      skip = go tail
      take binds = case mg of
        Nothing -> Just case binds of
          Nothing -> body
          Just v -> S.Assignments [ Tuple (S.BindVar v) scrut ] body
        Just _ -> Nothing
    case pat of
      S.MatchLiteral l | l == lit -> take Nothing
      S.MatchLiteral _ -> skip
      S.Discard -> take Nothing
      S.BindVar v -> take (Just v)
      S.MatchBoth v S.Discard -> take (Just v)
      S.MatchBoth v (S.MatchLiteral l) | l == lit -> take (Just v)
      S.MatchBoth _ (S.MatchLiteral _) -> skip
      S.MatchBoth _ _ -> skip
      S.MatchTuple _ -> skip
      S.MatchMap _ -> skip
      S.MatchList _ _ -> skip
caseOfLiteral _ _ = Nothing

-- | The failure the converter emits for an unmatched pattern (and which the
-- | demand analysis treats as unreachable).
isFailure :: ErlExpr -> Boolean
isFailure = case _ of
  S.FunCall (Just (S.Literal (S.Atom "erlang"))) (S.Literal (S.Atom "error"))
    [ S.Tupled [ S.Literal (S.Atom "fail"), S.Literal (S.String _) ] ] -> true
  _ -> false

-- | Recognize a call to a global Erlang pure function (one with no arguments).
globalThunk :: ErlExpr -> Maybe GlobalErl
-- Unqualified references to functions in this module.
globalThunk (S.FunCall Nothing (S.Literal (S.Atom name)) []) = Just (GlobalErl { module: Nothing, name })
-- Qualified references to PureScript functions in other modules.
globalThunk (S.FunCall (Just (S.Literal (S.Atom mod))) (S.Literal (S.Atom name)) [])
  | Just _ <- String.stripSuffix (String.Pattern "@ps") mod =
  Just (GlobalErl { module: Just mod, name: name })
globalThunk _ = Nothing

-- | The information we keep around for rewrites: how to get accessors of
-- | variables/global calls. (Nested accessors may still rewrite to accessors,
-- | though some will short-cut.)
type VRW =
  { locals :: SemigroupMap String Rewrites
  , calls :: SemigroupMap GlobalErl Rewrites
  }
data Rewrites = Rewrites ErlExpr (Map Accessor Rewrites)
instance Semigroup Rewrites where
  append (Rewrites e1 rws1) (Rewrites e2 rws2) = Rewrites e3 $ Map.unionWith append rws1 rws2
    where
    e3 = case e1, e2 of
      S.Var _ acsrs1, S.Var _ acsrs2
        | Array.length acsrs1 <= Array.length acsrs2
        -> e1
      _, _ -> e2

getVar :: String -> Accessors -> VRW -> ErlExpr
getVar name acsrs { locals: SemigroupMap vrw } = case Map.lookup name vrw of
  Nothing -> S.Var name acsrs
  Just rw0 ->
    let
      find1 (Rewrites e m) acs =
        case Map.lookup acs m of
          Just r -> r
          Nothing -> Rewrites (access acs e) Map.empty
    in foldl find1 rw0 acsrs # \(Rewrites e _) -> e

bindVarFrom :: ErlExpr -> ErlPattern -> Rewrites
bindVarFrom e S.Discard = Rewrites e Map.empty
bindVarFrom e (S.MatchLiteral _) = Rewrites e Map.empty
bindVarFrom _ (S.BindVar name) = Rewrites (S.Var name self) Map.empty
bindVarFrom _ (S.MatchBoth name pat) = bindVarFrom (S.Var name self) pat
bindVarFrom e (S.MatchMap kvs) = Rewrites e $ Map.fromFoldable $
  kvs <#> \(Tuple k pat) ->
    Tuple (AcsKey k) (bindVarFrom (access (AcsKey k) e) pat)
bindVarFrom e (S.MatchTuple vs) = Rewrites e $ Map.fromFoldable $
  vs # mapWithIndex \idx pat ->
    Tuple (AcsElement (idx + 1)) (bindVarFrom (access (AcsElement (idx + 1)) e) pat)
bindVarFrom e (S.MatchList _ _) = Rewrites e Map.empty

bindVar :: ErlPattern -> VRW -> VRW
bindVar (S.MatchBoth name pat) = \vrw ->
  vrw <> do
    { calls: mempty, locals: SemigroupMap $ Map.singleton name $ bindVarFrom (S.Var name self) pat }
bindVar _ = identity

bindVarWithin :: ErlExpr -> ErlPattern -> VRW -> VRW
bindVarWithin (S.Var name acsrs) pat = \vrw ->
  vrw <> do
    { calls: mempty, locals: _ } $
      SemigroupMap $ Map.singleton name $
        snd $ foldr
          (\acsr (Tuple soFar r) -> Tuple (Array.dropEnd 1 soFar) $ Rewrites (getVar name soFar vrw) $ Map.singleton acsr r)
          (Tuple (Array.dropEnd 1 acsrs) (bindVarFrom (getVar name acsrs vrw) pat))
          acsrs
bindVarWithin s pat | Just global <- globalThunk s = \vrw ->
  vrw <> do
    let e = applyCall unit global (callErl [])
    { calls: _, locals: mempty } $
      SemigroupMap $ Map.singleton global $
        bindVarFrom e pat
bindVarWithin _ pat = bindVar pat

bindVars :: forall f. Foldable f => f ErlPattern -> VRW -> VRW
bindVars = unwrap <<< foldMap (Endo <<< bindVar)

opr :: ErlExpr -> VRW -> ErlExpr
opr e = optimizePatternRewrite e
oprs :: forall f. Traversable f => f ErlExpr -> VRW -> (f ErlExpr)
oprs es = traverse opr es
oprss :: forall f g. Traversable f => Traversable g => f (g ErlExpr) -> VRW -> (f (g ErlExpr))
oprss ess = traverse (traverse opr) ess
oprg :: Maybe Guard -> VRW -> (Maybe Guard)
oprg mg = traverse (coerce opr) mg

-- | This optimizes patterns by looking up names bound in binders.
optimizePatternRewrite :: ErlExpr -> VRW -> ErlExpr
optimizePatternRewrite = case _ of
  S.Var name acsrs -> getVar name acsrs
  S.Assignments asgns ret -> do
    let
      asgn1 vrw (Tuple pat e) =
        -- I think some of this is needless complexity that ended up not
        -- being necessary?
        case S.optimizePattern pat, opr e vrw of
          S.Discard, e' | S.guardExpr e' -> { value: Nothing, accum: vrw }
          S.BindVar v', S.Var v [] -> { value: Nothing, accum: bindVarWithin (S.Var v' []) (S.BindVar v) vrw }
          S.MatchBoth v' pat', e'@(S.Var v []) ->
            { value: Just (Tuple pat' e'), accum: bindVarWithin e pat' (bindVarWithin (S.Var v' []) (S.BindVar v) vrw) }
          pat', e' ->
            { value: Just (Tuple pat' e'), accum: bindVarWithin e pat' vrw }
    { value: asgns', accum: vrw } <- \vrw0 -> mapAccumL asgn1 vrw0 asgns
    -- if Array.length (Array.nub (names <<< fst =<< asgns)) == Array.length (names <<< fst =<< asgns) then pure unit else
    --   unsafeCrashWith "Repeat names"
    pure $ S.Assignments (Array.catMaybes asgns') (opr ret vrw)
  S.Fun name cases -> do
    cases' <- for cases \(Tuple (FunHead pats mg) e) -> bindVars pats >>> do
      mg' <- oprg mg
      e' <- opr e
      pure $ Tuple (FunHead pats mg') e'
    pure $ S.Fun name cases'
  S.Case expr cases -> do
    expr' <- optimizePatternRewrite expr
    cases' <- for cases \(CaseClause pat mg e) -> bindVar pat >>> do
      mg' <- oprg mg
      e' <- opr e
      pure $ CaseClause pat mg' e'
    pure $ S.Case expr' (pruneUnreachableClauses cases')
  S.If cases -> do
    cases' <- for cases \(IfClause cond e) -> do
      cond' <- coerce opr cond
      e' <- opr e
      pure $ IfClause cond' e'
    pure $ optimizeIf cases'
    -- pure $ S.If cases'

  s | Just global <- globalThunk s -> \{ calls: SemigroupMap calls } ->
    case Map.lookup global calls of
      Just (Rewrites s' _) -> s'
      Nothing -> s

  e@(S.Literal _) -> pure e
  S.List es -> S.List <$> oprs es
  S.ListCons es e -> S.ListCons <$> oprs es <*> opr e
  S.Tupled es -> S.Tupled <$> oprs es
  S.Map kvs -> S.Map <$> traverse (bitraverse opr opr) kvs
  S.MapUpdate e kvs -> S.MapUpdate <$> opr e <*> traverse (bitraverse opr opr) kvs
  S.Record kvs -> S.Record <$> coerce (oprs (Compose kvs))
  S.RecordUpdate e kvs -> S.RecordUpdate <$> opr e <*> oprss kvs
  S.FunCall me e es -> S.FunCall <$> oprs me <*> opr e <*> oprs es
  S.FunName me e arity -> S.FunName <$> oprs me <*> opr e <@> arity
  S.Macro name margs -> S.Macro name <$> oprss margs
  S.BinOp op e1 e2 -> S.BinOp op <$> opr e1 <*> opr e2
  S.UnaryOp op e -> S.UnaryOp op <$> opr e
  S.BinaryAppend e1 e2 -> S.BinaryAppend <$> opr e1 <*> opr e2

-- | Drop case clauses that can never match because an earlier guardless
-- | clause already matches everything their pattern matches. The redundant
-- | branches come out of backend-optimizer's case elaboration (and survive
-- | `optimizeIf`), and erlc warns on each one ("this clause cannot match
-- | because a previous clause ... matches the same pattern").
pruneUnreachableClauses :: NonEmptyArray CaseClause -> NonEmptyArray CaseClause
pruneUnreachableClauses cases =
  fromMaybe cases $ NEA.fromArray $ foldl keep [] cases
  where
  keep acc c@(CaseClause pat _ _)
    | Array.any (\(CaseClause pat' mg' _) -> isNothing mg' && subsumes pat' pat) acc = acc
    | otherwise = Array.snoc acc c

-- | Does every value matched by the second pattern also match the first?
-- | Conservative: false when unsure. Variables only bind, so binding
-- | differences do not affect subsumption.
subsumes :: ErlPattern -> ErlPattern -> Boolean
subsumes = case _, _ of
  S.Discard, _ -> true
  S.BindVar _, _ -> true
  S.MatchBoth _ p, q -> subsumes p q
  p, S.MatchBoth _ q -> subsumes p q
  S.MatchLiteral l1, S.MatchLiteral l2 -> l1 == l2
  S.MatchTuple ps, S.MatchTuple qs ->
    Array.length ps == Array.length qs
      && Array.all identity (Array.zipWith subsumes ps qs)
  S.MatchList ps mp, S.MatchList qs mq ->
    Array.length ps == Array.length qs
      && Array.all identity (Array.zipWith subsumes ps qs)
      && case mp, mq of
        Nothing, Nothing -> true
        Just p, Just q -> subsumes p q
        _, _ -> false
  -- A map pattern matches any map with at least its keys, so fewer or equal
  -- constraints subsume more.
  S.MatchMap ps, S.MatchMap qs ->
    ps # Array.all \(Tuple k p) ->
      qs # Array.any \(Tuple k' q) -> k == k' && subsumes p q
  _, _ -> false

matchTag
  :: Guard
  -> Maybe
    { acsrs :: Array Accessor
    , arity :: Int
    , name :: String
    , tag :: String
    }
matchTag (S.Guard (S.Macro "IS_KNOWN_TAG" (Just args)))
  | [S.Literal (S.Atom tag), S.Literal (S.Integer arity), S.Var name acsrs] <- NEA.toArray args
  = Just { tag, arity, name, acsrs }
matchTag _ = Nothing

-- | Admittedly this is mostly vanity, but it produces nicer Erlang to turn
-- | the style of branching produced by backend-optimizer back into idiomatic
-- | Erlang case expressions.
optimizeIf :: NonEmptyArray IfClause -> ErlExpr
optimizeIf cases = case NEA.head cases of
  IfClause (S.Guard (S.Literal (S.Atom "true"))) body -> body
  IfClause cond _
    | Just { name, acsrs } <- matchTag cond
    , Just newCases <- caseOn name acsrs cases
    ->
      S.Case (S.Var name acsrs) $ pruneUnreachableClauses $ NEA.appendArray newCases $
        case NEA.fromArray (NEA.drop (NEA.length newCases) cases) of
          Nothing -> []
          Just fallbacks -> pure $
            CaseClause S.Discard Nothing
              (optimizeIf fallbacks)
  _ -> S.If cases

caseOn :: String -> Array Accessor -> NonEmptyArray IfClause -> Maybe (NonEmptyArray CaseClause)
caseOn name acsrs cases = NEA.fromArray <=< sequence $ NEA.takeWhile isJust $
  cases <#> case _ of
    IfClause cond matching
      | Just { tag, arity, name: name', acsrs: acsrs' } <- matchTag cond
      , matchHere <- S.MatchTuple $ [S.MatchLiteral (S.Atom tag)] <> Array.replicate arity S.Discard
      , name == name', acsrs == acsrs'
      , Just (Tuple pat body) <- reassign name acsrs matching
      , Just pat' <- zipPat matchHere pat
      -> Just (CaseClause pat' Nothing body)
    _ -> Nothing


reassign :: String -> Array Accessor -> ErlExpr -> Maybe (Tuple ErlPattern ErlExpr)
reassign name acsrs (S.Assignments [] e) =
  reassign name acsrs e
reassign name acsrs (S.Assignments a1 (S.Assignments a2 e)) =
  reassign name acsrs (S.Assignments (a1 <> a2) e)
reassign name acsrs (S.Assignments asgns e) =
  let
    matches (Tuple _ (S.Var name' acsrs')) = name == name' && acsrs == acsrs'
    matches _ = false
  in case Array.partition matches asgns of
    { yes, no } | Just pat <- zipPats (map fst yes) ->
      Just $ Tuple pat case no of
        [] -> e
        _ -> S.Assignments no e
    _ -> Nothing
reassign _ _ e = Just (Tuple S.Discard e)

zipPats :: Array ErlPattern -> Maybe ErlPattern
zipPats pats = foldl (\mp p -> mp >>= zipPat p) (Just S.Discard) pats

zipPat :: ErlPattern -> ErlPattern -> Maybe ErlPattern
zipPat S.Discard p = Just p
zipPat p S.Discard = Just p
zipPat (S.BindVar v) p = Just $ S.MatchBoth v p
zipPat p (S.BindVar v) = Just $ S.MatchBoth v p
zipPat (S.MatchBoth v p1) p2 = S.MatchBoth v <$> zipPat p1 p2
zipPat p1 (S.MatchBoth v p2) = S.MatchBoth v <$> zipPat p1 p2
zipPat (S.MatchLiteral l1) (S.MatchLiteral l2) =
  S.MatchLiteral l1 <$ guard (l1 == l2)
zipPat (S.MatchTuple t1) (S.MatchTuple t2) | Array.length t1 == Array.length t2 =
  S.MatchTuple <$> sequence (Array.zipWith zipPat t1 t2)
zipPat _ _ = Nothing

--------------------------------------------------------------------------------
-- Scrutinee fusion                                                           --
--------------------------------------------------------------------------------

-- | Fuse a `case` over the result of a known Maybe-returning "view" call into
-- | a direct match on the underlying value, eliminating the intermediate
-- | `{just, _}`/record allocation that exists only to be scrutinized:
-- |
-- |     V = erl_data_list_types@ps:uncons(L),      case L of
-- |     case V of                                    [] -> A;
-- |       {nothing} -> A;                     =>     [H | T] -> B
-- |       {just, #{head := H, tail := T}} -> B     end
-- |     end
-- |
-- | and `Erl.Data.Map.lookup` similarly to `maps:find` (map patterns cannot
-- | take arbitrary key expressions, but `maps:find` still removes the
-- | `{just, _}` re-wrap on top of `{ok, _}`).
-- |
-- | The rewrite is clause-for-clause, preserving order, guards and any
-- | fallthrough behaviour of refutable sub-patterns. It bails whenever the
-- | Maybe value itself escapes: bound by the pattern (`BindVar`/`MatchBoth`),
-- | referenced anywhere in a clause body or guard, or rebound (pinned) by a
-- | clause pattern.
fuseScrutinees :: ErlExpr -> ErlExpr
fuseScrutinees = go
  where
  go e0 = do
    let e1 = mapChildExprs go e0
    fromMaybe e1 (fuse1 e1)

fuse1 :: ErlExpr -> Maybe ErlExpr
fuse1 = case _ of
  S.Case scrut clauses -> fuseView scrut clauses
  S.Assignments asgns body -> fuseBoundViews asgns body
  _ -> Nothing

-- | Within an assignment block, a binding `V = <view call>` whose variable's
-- | ONLY use in the rest of the block is as the scrutinee of a single `case`
-- | can be fused in place: the binding is dropped and the case rewritten
-- | against the underlying value. The view calls are pure and cannot throw on
-- | well-typed input, so evaluating them at the case position instead of the
-- | binding position is unobservable.
fuseBoundViews :: Array (Tuple ErlPattern ErlExpr) -> ErlExpr -> Maybe ErlExpr
fuseBoundViews asgns body = go' [] asgns
  where
  go' _ [] = Nothing
  go' before after = do
    { head: asgn, tail: rest } <- Array.uncons after
    case asgn of
      Tuple (S.BindVar v) call | isViewCall call -> do
        let scope = if Array.null rest then body else S.Assignments rest body
        case fuseUniqueCaseUse v call scope of
          Just scope' -> Just do
            let before' = before <> []
            case scope' of
              S.Assignments rest' body' | not Array.null before' ->
                S.Assignments (before' <> rest') body'
              _ | Array.null before' -> scope'
              _ -> S.Assignments before' scope'
          Nothing -> go' (before <> [ asgn ]) rest
      _ -> go' (before <> [ asgn ]) rest

isViewCall :: ErlExpr -> Boolean
isViewCall = case _ of
  S.FunCall (Just (S.Literal (S.Atom "erl_data_list_types@ps"))) (S.Literal (S.Atom "uncons")) [ _ ] -> true
  S.FunCall (Just (S.Literal (S.Atom "erl_data_map@ps"))) (S.Literal (S.Atom "lookup")) [ _, _ ] -> true
  _ -> false

-- | Fuse the `case` over `v` when every use of `v` in scope is either the
-- | scrutinee itself or a rewritable use INSIDE one of its clauses (see
-- | `unconsClauseBound`), and no pattern in scope rebinds (pins) `v`. The
-- | final `usesVar` check is the safety net: any use the clause rewriting
-- | could not eliminate vetoes the fusion.
fuseUniqueCaseUse :: String -> ErlExpr -> ErlExpr -> Maybe ErlExpr
fuseUniqueCaseUse v call scope = do
  guardB (not (patternBinds v scope))
  clauses <- unwrap (findCaseOn v scope)
  let usesInClauses = sum (NEA.toArray clauses <#> \(CaseClause _ mg b) -> countVarUses v b + maybe 0 (coerce (countVarUses v)) mg)
  guardB (countVarUses v scope == 1 + usesInClauses)
  fused <- fuseViewBound v call clauses
  let scope' = rewriteCasesOn v fused scope
  guardB (not (usesVar v scope'))
  pure scope'
  where
  guardB true = Just unit
  guardB false = Nothing

-- | Like `fuseView`, but for a case over a *named* binding of the view result,
-- | where clause bodies may reference the name: both views go through
-- | use-rewriting variants.
fuseViewBound :: String -> ErlExpr -> NonEmptyArray CaseClause -> Maybe ErlExpr
fuseViewBound v call clauses = case call of
  S.FunCall (Just (S.Literal (S.Atom "erl_data_list_types@ps"))) (S.Literal (S.Atom "uncons")) [ lst ] ->
    S.Case lst <$> traverse (unconsClauseBound v) clauses
  S.FunCall (Just (S.Literal (S.Atom "erl_data_map@ps"))) (S.Literal (S.Atom "lookup")) [ k, m ] ->
    S.Case (S.callGlobal "maps" "find" [ k, m ]) <$> traverse (findClauseBound v) clauses
  _ -> fuseView call clauses

-- | Bound-scrutinee lookup clause: `{nothing}` -> `error` (bare uses of the
-- | Maybe become the literal), `{just, P}` -> `{ok, P}` with a fresh payload
-- | name bound when the clause references the Maybe: `{just, X} = V`
-- | re-matches become direct matches of X against the payload name,
-- | `element(2, V)` accesses become the name, and a single remaining bare use
-- | of V is reconstructed as `{just, Payload}` (allocation-neutral - the
-- | original allocated it at the lookup).
findClauseBound :: String -> CaseClause -> Maybe CaseClause
findClauseBound v (CaseClause pat0 mg body) = case dropUnusedBind mg body pat0 of
  S.MatchTuple [ S.MatchLiteral (S.Atom "nothing") ] -> do
    let sub = substituteBareVar v (S.Tupled [ S.atomLiteral "nothing" ])
    Just (CaseClause (S.MatchLiteral (S.Atom "error")) (coerce sub <$> mg) (sub body))
  S.MatchTuple [ S.MatchLiteral (S.Atom "just"), payload ] -> do
    let pName = v <> "@@fusedVal"
    let rw = rewriteLookupUses { v, pName }
    let body'0 = rw body
    let
      body' =
        if countBareUses v body'0 == 1 then
          substituteBareVar v (S.Tupled [ S.atomLiteral "just", S.Var pName [] ]) body'0
        else body'0
    let mg' = coerce rw <$> mg
    let
      payload' =
        if usesVar pName body' || maybe false (coerce (usesVar pName)) mg' then andMatch pName payload
        else payload
    Just (CaseClause (S.MatchTuple [ S.MatchLiteral (S.Atom "ok"), payload' ]) mg' body')
  S.Discard ->
    Just (CaseClause S.Discard mg body)
  _ -> Nothing

type LookupRewrite = { v :: String, pName :: String }

rewriteLookupUses :: LookupRewrite -> ErlExpr -> ErlExpr
rewriteLookupUses r = goRw
  where
  goRw = case _ of
    e@(S.Var v' acsrs) | v' == r.v -> case Array.uncons acsrs of
      Just { head: AcsElement 2, tail } -> S.Var r.pName tail
      _ -> e
    S.FunCall (Just (S.Literal (S.Atom "erlang"))) (S.Literal (S.Atom "element")) [ S.Literal (S.Integer 2), S.Var v' [] ]
      | v' == r.v -> S.Var r.pName []
    S.Assignments asgns body -> S.Assignments (rwAsgn <$> asgns) (goRw body)
    e -> mapChildExprs goRw e

  rwAsgn (Tuple pat ex) = case pat, ex of
    S.MatchTuple [ S.MatchLiteral (S.Atom "just"), payloadPat ], S.Var v' []
      | v' == r.v -> Tuple payloadPat (S.Var r.pName [])
    _, _ -> Tuple pat (goRw ex)

countVarUses :: String -> ErlExpr -> Int
countVarUses v = unwrap <<< S.visit case _ of
  S.Var v' _ | v' == v -> Additive 1
  _ -> Additive 0

patternBinds :: String -> ErlExpr -> Boolean
patternBinds v = unwrap <<< S.visit case _ of
  S.Assignments asgns _ -> Disj (Array.any (Array.elem v <<< names <<< fst) asgns)
  S.Case _ cs -> Disj (NEA.any (\(CaseClause p _ _) -> Array.elem v (names p)) cs)
  S.Fun _ heads -> Disj (Array.any (\(Tuple (FunHead ps _) _) -> Array.any (Array.elem v <<< names) ps) heads)
  _ -> Disj false

-- | Find the `case V of` - but never inside a `fun`: moving the (pure) view
-- | call into a closure could re-evaluate it on every invocation.
-- | Bound-scrutinee uncons clause: like `unconsClause`, but uses of the bound
-- | Maybe var inside the clause are rewritten against the fused match:
-- |   - in the `{nothing}` clause, a bare use becomes the literal `{nothing}`;
-- |   - in the `{just, _}` clause, fresh head/tail names are bound by the list
-- |     pattern, and
-- |       * `<just-destructure> = V` assignments become direct matches on
-- |         those names,
-- |       * accessor chains (`element(2, V)` + `map_get(head/tail, _)`, or via
-- |         the clause's own payload binding) become the names.
-- | Anything not rewritten trips the caller's final `usesVar` veto.
unconsClauseBound :: String -> CaseClause -> Maybe CaseClause
unconsClauseBound v (CaseClause pat0 mg body) = case pat0 of
  S.MatchTuple [ S.MatchLiteral (S.Atom "nothing") ] -> do
    let sub = substituteBareVar v (S.Tupled [ S.atomLiteral "nothing" ])
    Just (CaseClause (S.MatchList [] Nothing) (coerce sub <$> mg) (sub body))
  S.Discard ->
    Just (CaseClause S.Discard mg body)
  _ -> case dropUnusedBind mg body pat0 of
    S.MatchTuple [ S.MatchLiteral (S.Atom "just"), payload0 ] -> do
      let hName = v <> "@@fusedHd"
      let tName = v <> "@@fusedTl"
      let
        clauseAlias = case payload0 of
          S.MatchBoth pv _ -> [ pv ]
          S.BindVar pv -> [ pv ]
          _ -> []
        -- Payload binders of re-matches inside the body join the alias set,
        -- so accessor uses THROUGH them rewrite too.
        rematchAliases = collectRematchAliases v body
        rw = rewriteJustUses { v, payloadAliases: clauseAlias <> rematchAliases, hName, tName, origBody: body }
        body'0 = rw body
        -- A single remaining bare use of the whole Maybe value is replaced by
        -- reconstructing it - allocation-neutral (the original allocated it at
        -- the uncons) and it unblocks fusing every other path.
        body' =
          if countBareUses v body'0 == 1 then
            substituteBareVar v (S.Tupled [ S.atomLiteral "just", S.Map [ Tuple (S.atomLiteral "head") (S.Var hName []), Tuple (S.atomLiteral "tail") (S.Var tName []) ] ]) body'0
          else body'0
        mg' = coerce rw <$> mg
      -- Converting a re-match dropped its payload binder: if any such binder
      -- still has uses the rewriting could not reach, fusing would leave an
      -- unbound variable - veto.
      guardB (Array.all (\pv -> not (usesVar pv body') && not (maybe false (coerce (usesVar pv)) mg')) rematchAliases)
      -- Re-run the unused-binding strip against the REWRITTEN body: the
      -- payload binding is typically only referenced by the uses we just
      -- redirected to the fresh names.
      Tuple ph pt <- unconsPayload (dropUnusedBind mg' body' payload0)
      let ph' = if usesVar hName body' || maybe false (coerce (usesVar hName)) mg' then andMatch hName ph else ph
      let pt' = if usesVar tName body' || maybe false (coerce (usesVar tName)) mg' then andMatch tName pt else pt
      Just (CaseClause (S.MatchList [ ph' ] (Just pt')) mg' body')
    S.MatchTuple [ S.MatchLiteral (S.Atom "nothing") ] -> do
      let sub = substituteBareVar v (S.Tupled [ S.atomLiteral "nothing" ])
      Just (CaseClause (S.MatchList [] Nothing) (coerce sub <$> mg) (sub body))
    S.Discard ->
      Just (CaseClause S.Discard mg body)
    _ -> Nothing
  where
  guardB true = Just unit
  guardB false = Nothing

descPat :: Int -> ErlPattern -> String
descPat 0 _ = "..."
descPat n p0 = p0 # case _ of
  S.Discard -> "_"
  S.BindVar bv -> "bind:" <> bv
  S.MatchLiteral (S.Atom a) -> "atom:" <> a
  S.MatchLiteral _ -> "lit"
  S.MatchBoth bv p -> bv <> "@" <> descPat (n - 1) p
  S.MatchMap kvs -> "#{" <> Array.intercalate "," (kvs <#> \(Tuple k p) -> k <> ":=" <> descPat (n - 1) p) <> "}"
  S.MatchTuple ps -> "{" <> Array.intercalate "," (descPat (n - 1) <$> ps) <> "}"
  S.MatchList ps mp -> "[" <> Array.intercalate "," (descPat (n - 1) <$> ps) <> "|" <> maybe "nil" (descPat (n - 1)) mp <> "]"

-- | Payload binders of `{just, PV = #{...}} = V` re-matches in the clause.
collectRematchAliases :: String -> ErlExpr -> Array String
collectRematchAliases v = S.visit case _ of
  S.Assignments asgns _ ->
    asgns # Array.foldMap \(Tuple pat ex) -> case pat, ex of
      S.MatchTuple [ S.MatchLiteral (S.Atom "just"), S.MatchBoth pv _ ], S.Var v' [] | v' == v -> [ pv ]
      _, _ -> []
  _ -> []

countBareUses :: String -> ErlExpr -> Int
countBareUses v = unwrap <<< S.visit case _ of
  S.Var v' [] | v' == v -> Additive 1
  _ -> Additive 0

substituteBareVar :: String -> ErlExpr -> ErlExpr -> ErlExpr
substituteBareVar v replacement = goSub
  where
  goSub = case _ of
    S.Var v' [] | v' == v -> replacement
    e -> mapChildExprs goSub e

type JustRewrite = { v :: String, payloadAliases :: Array String, hName :: String, tName :: String, origBody :: ErlExpr }

rewriteJustUses :: JustRewrite -> ErlExpr -> ErlExpr
rewriteJustUses r = goRw
  where
  goRw = case _ of
    e@(S.Var name acsrs) -> fromMaybe e (rewriteAccess r name acsrs)
    -- The same accesses can be spelled as explicit calls rather than
    -- Var accessors; the printer renders both identically.
    S.FunCall (Just (S.Literal (S.Atom "erlang"))) (S.Literal (S.Atom "map_get")) [ S.Literal (S.Atom k), payloadE ]
      | isPayloadExpr payloadE && k == "head" -> S.Var r.hName []
      | isPayloadExpr payloadE && k == "tail" -> S.Var r.tName []
    S.Assignments asgns body -> S.Assignments (asgns >>= rwAsgn) (goRw body)
    e -> mapChildExprs goRw e

  isPayloadExpr = case _ of
    S.Var name [ AcsElement 2 ] -> name == r.v
    S.Var name [] -> Array.elem name r.payloadAliases
    S.FunCall (Just (S.Literal (S.Atom "erlang"))) (S.Literal (S.Atom "element")) [ S.Literal (S.Integer 2), S.Var name [] ] -> name == r.v
    _ -> false

  -- `{just, <payload>} = V` (or `<payload> = <payload alias/accessor>`)
  -- assignments become direct matches of the payload's head/tail patterns
  -- against the fresh names.
  rwAsgn (Tuple pat ex) = case pat, ex of
    S.MatchTuple [ S.MatchLiteral (S.Atom "just"), payload ], S.Var v' []
      | v' == r.v
      , Just asgns' <- payloadMatches (stripUnusedWrappers payload) -> asgns'
    _, ex'
      | isPayloadRefExpr ex'
      , Just asgns' <- payloadMatches (stripUnusedWrappers pat) -> asgns'
    _, _ -> [ Tuple pat (goRw ex) ]

  -- A demand-pass `PV = #{...}` wrapper around the payload can go if PV is
  -- never read in the (original) clause body; a wrapper that IS read would
  -- need the record materialized, so leave it and let the veto fire.
  stripUnusedWrappers = case _ of
    S.MatchBoth pv inner | not (usesVar pv r.origBody) || Array.elem pv r.payloadAliases -> stripUnusedWrappers inner
    p -> p

  isPayloadRef name acsrs =
    (name == r.v && acsrs == [ AcsElement 2 ])
      || (Array.elem name r.payloadAliases && Array.null acsrs)

  isPayloadRefExpr = case _ of
    S.Var name acsrs -> isPayloadRef name acsrs
    S.FunCall (Just (S.Literal (S.Atom "erlang"))) (S.Literal (S.Atom "element")) [ S.Literal (S.Integer 2), S.Var name [] ] -> name == r.v
    _ -> false

  payloadMatches = case _ of
    S.MatchMap kvs | Array.all (\(Tuple k _) -> k == "head" || k == "tail") kvs ->
      Just $ kvs <#> \(Tuple k p) ->
        Tuple p (S.Var (if k == "head" then r.hName else r.tName) [])
    _ -> Nothing

  rewriteAccess :: JustRewrite -> String -> Accessors -> Maybe ErlExpr
  rewriteAccess { v, payloadAliases, hName, tName } name acsrs = do
    rest0 <-
      if name == v then case Array.uncons acsrs of
        Just { head: AcsElement 2, tail } -> Just tail
        _ -> Nothing
      else if Array.elem name payloadAliases then Just acsrs
      else Nothing
    { head: acs, tail: rest } <- Array.uncons rest0
    case acs of
      AcsKey "head" -> Just (S.Var hName rest)
      AcsKey "tail" -> Just (S.Var tName rest)
      _ -> Nothing

findCaseOn :: String -> ErlExpr -> First (NonEmptyArray CaseClause)
findCaseOn v = S.visit' case _ of
  S.Fun _ _ -> ShortCircuit (First Nothing)
  S.Case (S.Var v' []) clauses | v' == v -> Append (First (Just clauses))
  _ -> Append (First Nothing)

rewriteCasesOn :: String -> ErlExpr -> ErlExpr -> ErlExpr
rewriteCasesOn v replacement = goAll
  where
  goAll e = case e of
    S.Case (S.Var v' []) _ | v' == v -> replacement
    _ -> mapChildExprs goAll e

-- | Does the clause mention the variable at all - in its body, its guard, or
-- | (as an Erlang pin, since Erlang has no shadowing) its pattern?
clauseTouches :: String -> CaseClause -> Boolean
clauseTouches v (CaseClause pat mg body) =
  Array.elem v (names pat)
    || usesVar v body
    || maybe false (coerce (usesVar v)) mg

usesVar :: String -> ErlExpr -> Boolean
usesVar v = unwrap <<< S.visit case _ of
  S.Var v' _ | v' == v -> Disj true
  _ -> Disj false

fuseView :: ErlExpr -> NonEmptyArray CaseClause -> Maybe ErlExpr
fuseView (S.FunCall (Just (S.Literal (S.Atom "erl_data_list_types@ps"))) (S.Literal (S.Atom "uncons")) [ lst ]) clauses =
  S.Case lst <$> traverse unconsClause clauses
fuseView (S.FunCall (Just (S.Literal (S.Atom "erl_data_map@ps"))) (S.Literal (S.Atom "lookup")) [ k, m ]) clauses =
  S.Case (S.callGlobal "maps" "find" [ k, m ]) <$> traverse findClause clauses
fuseView _ _ = Nothing

-- | `{nothing}` -> `[]`; `{just, #{head := PH, tail := PT}}` -> `[PH | PT]`.
-- | Refutable sub-patterns keep their fallthrough position. A payload (or
-- | whole-Maybe) binding that the clause never uses - the demand pass invents
-- | one for every payload it destructures - is dropped; a binding that IS used
-- | aborts the fusion (the record would need materializing).
unconsClause :: CaseClause -> Maybe CaseClause
unconsClause (CaseClause pat0 mg body) = case dropUnusedBind mg body pat0 of
  S.MatchTuple [ S.MatchLiteral (S.Atom "nothing") ] ->
    Just (CaseClause (S.MatchList [] Nothing) mg body)
  S.MatchTuple [ S.MatchLiteral (S.Atom "just"), payload ] -> do
    Tuple ph pt <- unconsPayload (dropUnusedBind mg body payload)
    Just (CaseClause (S.MatchList [ ph ] (Just pt)) mg body)
  S.Discard ->
    Just (CaseClause S.Discard mg body)
  _ -> Nothing

-- | Strip `V = <pat>` / bare `V` bindings whose variable the clause never
-- | reads - they only exist to be inspected, which the fused pattern now does
-- | directly.
dropUnusedBind :: Maybe Guard -> ErlExpr -> ErlPattern -> ErlPattern
dropUnusedBind mg body = case _ of
  S.MatchBoth v inner | not (usedInClause v) -> dropUnusedBind mg body inner
  S.BindVar v | not (usedInClause v) -> S.Discard
  p -> p
  where
  usedInClause v = usesVar v body || maybe false (coerce (usesVar v)) mg

unconsPayload :: ErlPattern -> Maybe (Tuple ErlPattern ErlPattern)
unconsPayload = case _ of
  S.MatchMap kvs | Array.all (\(Tuple k _) -> k == "head" || k == "tail") kvs ->
    Just $ Tuple (patFor "head" kvs) (patFor "tail" kvs)
  S.Discard ->
    Just (Tuple S.Discard S.Discard)
  _ -> Nothing
  where
  patFor k kvs = maybe S.Discard snd (Array.find (fst >>> eq k) kvs)

-- | `{nothing}` -> `error`; `{just, P}` -> `{ok, P}` - the shapes of
-- | `maps:find`. Clause-for-clause; aborts if the Maybe value is bound.
findClause :: CaseClause -> Maybe CaseClause
findClause (CaseClause pat mg body) = case pat of
  S.MatchTuple [ S.MatchLiteral (S.Atom "nothing") ] ->
    Just (CaseClause (S.MatchLiteral (S.Atom "error")) mg body)
  S.MatchTuple [ S.MatchLiteral (S.Atom "just"), payload ] ->
    Just (CaseClause (S.MatchTuple [ S.MatchLiteral (S.Atom "ok"), payload ]) mg body)
  S.Discard ->
    Just (CaseClause S.Discard mg body)
  _ -> Nothing

-- | Plain one-level functorial map over sub-expressions.
mapChildExprs :: (ErlExpr -> ErlExpr) -> ErlExpr -> ErlExpr
mapChildExprs f = case _ of
  e@(S.Literal _) -> e
  e@(S.Var _ _) -> e
  S.List es -> S.List (f <$> es)
  S.ListCons es e -> S.ListCons (f <$> es) (f e)
  S.Tupled es -> S.Tupled (f <$> es)
  S.Map kvs -> S.Map (kvs <#> \(Tuple k v) -> Tuple (f k) (f v))
  S.MapUpdate e kvs -> S.MapUpdate (f e) (kvs <#> \(Tuple k v) -> Tuple (f k) (f v))
  S.Record kvs -> S.Record (map f <$> kvs)
  S.RecordUpdate e kvs -> S.RecordUpdate (f e) (map f <$> kvs)
  S.Assignments asgns e -> S.Assignments (map f <$> asgns) (f e)
  S.Fun name heads -> S.Fun name $ heads <#> \(Tuple (FunHead pats mg) b) ->
    Tuple (FunHead pats (coerce f <$> mg)) (f b)
  S.FunCall me e es -> S.FunCall (f <$> me) (f e) (f <$> es)
  S.FunName me e arity -> S.FunName (f <$> me) (f e) arity
  S.Macro name margs -> S.Macro name (map f <$> margs)
  S.If cs -> S.If $ cs <#> \(IfClause g b) -> IfClause (coerce f g) (f b)
  S.Case e cs -> S.Case (f e) $ cs <#> \(CaseClause p mg b) ->
    CaseClause p (coerce f <$> mg) (f b)
  S.BinOp op a b -> S.BinOp op (f a) (f b)
  S.UnaryOp op a -> S.UnaryOp op (f a)
  S.BinaryAppend a b -> S.BinaryAppend (f a) (f b)

-- | Renaming turns every binding nothing reads into `_`, after the demand
-- | pass has built its assignment patterns, so those patterns are left with
-- | parts that bind nothing: `#{busy := _, sources := S} = PData`, or
-- | `{just, _}` inside one. Each still costs the BEAM a key lookup or a tag
-- | test. In an assignment (unlike a case clause or a function head) a pattern
-- | does not choose a branch: the code before it has already established the
-- | shape, by the value's type or by a guard on its tag. So a part that binds
-- | nothing can go, and an assignment left binding nothing goes too when its
-- | right-hand side is only a variable or a field or element read of one.
pruneAssignedPatterns :: ErlExpr -> ErlExpr
pruneAssignedPatterns = go
  where
  go e0 = case mapChildExprs go e0 of
    S.Assignments asgns body -> case Array.mapMaybe pruneAssignment asgns of
      [] -> body
      asgns' -> S.Assignments asgns' body
    e1 -> e1

  pruneAssignment (Tuple pat e) = case pruneBindingPattern pat of
    S.Discard | isPureRead e -> Nothing
    pat' -> Just (Tuple pat' e)

-- | The parts of a pattern that bind something, as an assignment needs them.
pruneBindingPattern :: ErlPattern -> ErlPattern
pruneBindingPattern = case _ of
  S.MatchMap kvs ->
    case Array.filter (notEq S.Discard <<< snd) (map pruneBindingPattern <$> kvs) of
      [] -> S.Discard
      kvs' -> S.MatchMap kvs'
  S.MatchTuple ps -> do
    let ps' = pruneBindingPattern <$> ps
    if Array.all bindsNothing ps' then S.Discard else S.MatchTuple ps'
  S.MatchBoth v p -> case pruneBindingPattern p of
    S.Discard -> S.BindVar v
    p' -> S.MatchBoth v p'
  p -> p
  where
  bindsNothing = case _ of
    S.Discard -> true
    S.MatchLiteral _ -> true
    _ -> false

-- | A variable, a literal, or `erlang:element` / `erlang:map_get` of one:
-- | nothing to evaluate for its effects.
isPureRead :: ErlExpr -> Boolean
isPureRead = case _ of
  S.Var _ _ -> true
  S.Literal _ -> true
  S.FunCall (Just (S.Literal (S.Atom "erlang"))) (S.Literal (S.Atom fn)) [ S.Literal _, e ]
    | fn == "element" || fn == "map_get" -> isPureRead e
  _ -> false
