{-# LANGUAGE DataKinds #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE KindSignatures #-}

-- Resolved scheduling vocabulary for review. Keys refer to entries in
-- typed, immutable source/interface or protocol tables. No RTL names.
module ModuleSchedule
  ( ModuleAnnotations(..), ScheduleRecipe(..), ModuleSchedule(..)
  , Public(..), Local(..), Owner(..), Key(..), Scoped(..), Name(..), Port
  , Term(..), Block(..), Predicate(..), Span(..), Lag(..), at, unrestricted
  , Ref(..), Selector(..), Role(..), Event(..), Signal(..), Guard(..)
  , Row(..), Clause(..), Timing(..), End(..), Side(..), Obligation(..)
  , Mask(..), free, before, separate, conflict, intersect, reverseMask
  , LocalConstraint(..), Assertion(..), Selection(..), Frame(..), Invocation(..)
  , Origin(..), Route(..), Control(..), Cut(..), Live(..), Commitments(..), PolicyBody(..)
  ) where

import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Numeric.Natural (Natural)

-- The two central artifacts and a partial input to specialization.
-- The referenced interface owns signatures and functional meaning.
data ModuleAnnotations = ModuleAnnotations
  { publicInterface :: Key 'Interface
  , parameters      :: [Key 'Parameter]
  , publicContract  :: Block (Row Public)
  }

data ScheduleRecipe = ScheduleRecipe
  { recipeBody   :: Key 'Body
  , witnesses    :: [Key 'Parameter] -- private, one valuation per instance
  , constraints  :: Block LocalConstraint
  }

-- A specialization of a known body. All references, including the
-- controller, must resolve before this becomes an admissible witness.
data ModuleSchedule = ModuleSchedule
  { scheduledBody :: Key 'Body
  , exported      :: Selection
  , bindings      :: Map (Key 'Parameter) Integer
  , children      :: Map (Key 'Child) Selection
  , frames        :: Map Owner Frame
  , invocations   :: Map (Key 'Site) Invocation
  , routes        :: [Route]
  , causalPaths   :: [(Guard Local, Signal Local, Signal Local)]
  , control       :: Control
  }

-- Each key is in a separate namespace. Numbers stand for resolved IDs.
data Name = Interface | Body | Parameter | Index | Method | Auto | Rule | Child
          | Site | Value | Condition | Protocol | ObligationId | View | Policy
          | ReleaseId | Group | Slot | OwnerId | OccurrenceId | Profile
type role Key nominal
newtype Key (k :: Name) = Key Int deriving (Eq, Ord, Show)

-- Each scoped key has to resolve against the matching public or local
-- symbol table, including symbols reachable through other definitions.
type role Scoped nominal nominal
newtype Scoped n (k :: Name) = Scoped (Key k) deriving (Eq, Ord, Show)
type Port = Key 'Method

data Public = MethodPort Port | Autonomous (Key 'Auto)
  deriving (Eq, Ord, Show)
data Owner = External Public | Internal (Key 'Rule)
  deriving (Eq, Ord, Show)
data Local = Root Owner | Call (Key 'Site)
  deriving (Eq, Ord, Show)

-- Structural choices bind once per instance. A shared index binder is
-- different from taking the product of two groups in a pair row.
data Term = Lit Integer | Param (Key 'Parameter) | Bound (Key 'Index)
          | Add Term Term | Neg Term
data Predicate = Equal Term Term | AtMost Term Term | Not Predicate
               | Both Predicate Predicate
data Block a = Emit a | All [Block a]
             | ForEach (Key 'Index) Term (Block a)  -- 0 <= index < size
             | Choose Predicate (Block a) (Block a)
             | RequireStatic Predicate

data Span t = Span (Maybe t) (Maybe t)  -- inclusive, missing end is unbounded
data Lag = Lag { clockLag :: Span Term, rankLag :: Span Term }
at :: t -> Span t
at x = Span (Just x) (Just x)
unrestricted :: Span t
unrestricted = Span Nothing Nothing

-- A slot is a binder for an occurrence, independent of payload, owner,
-- and concrete port. Two slots may select the same method. Selectors
-- are evaluated in their enclosing namespace and index environment.
data Selector n = Named n [Term] | GroupOf (NonEmpty (Selector n))
                | NamedGroup (Scoped n 'Group) [Term]
data Ref n = Ref (Key 'Slot) (Selector n)
data Role = Ready | Accept | Sample | SampleEnd | Result | ResultEnd
          | Publish | Release (Key 'ReleaseId)
  deriving (Eq, Ord, Show)
data Event n = Init | At (Ref n) Role | EnclosingPublish (Ref n)
data Signal n = Request (Ref n) | Enable (Ref n) | ReadyBit (Ref n)
              | Argument (Ref n) | Returned (Ref n)
data Guard n = Always | Observed (Scoped n 'Condition) [Ref n]
             | Unless (Guard n) | And (Guard n) (Guard n)

-- Rows are conjoined. A guard is a runtime test, never a static binding.
-- Observations, groups and protocol keys resolve in the scope of n.
data Row n = When (Guard n) (Clause n)
data Clause n
  = PlacementOf (Ref n) (Ref n) Lag Mask
  | Unavailable (Ref n)
  | Time (Event n) Timing (Event n)
  | Path (Signal n) (Signal n)
  | Oblige Side (Obligation n)
data Timing = Earlier | NoLater | Coincident | Cycles (Span Term)
data End n = Through (Event n) | Before (Event n) | UntilNext (Event n)
data Side = Require | Guarantee
data Obligation n
  = Valid (Event n) (End n)
  | AlwaysReady (Ref n)
  | ReadyAt (Ref n) (Event n) Term
  | Activate (Ref n) (Event n)
  | Quiescent [Scoped n 'ObligationId]
  | ProtocolUse (Scoped n 'Protocol) [Ref n] [Term]

-- The three placements apply to distinct participating occurrences.
-- Before permits a joint owner. Combining before with separate yields SBR.
data Mask = Mask { joint :: Bool, leftFirst :: Bool, rightFirst :: Bool }
  deriving (Eq, Show)

free, before, separate, conflict :: Mask
free     = Mask True  True  True
before   = Mask True  True  False
separate = Mask False True  True
conflict = Mask False False False

intersect :: Mask -> Mask -> Mask
intersect (Mask a b c) (Mask x y z) = Mask (a && x) (b && y) (c && z)
reverseMask :: Mask -> Mask
reverseMask (Mask a b c) = Mask a c b

-- Private instructions live on the source's rules and call sites.
data LocalConstraint
  = Constrain (Row Local)
  | BindChild (Key 'Child) (Key 'Parameter) Term
  | BindExport (Key 'Parameter) Term
  | Prefer (Guard Local) (Selector Local) (Selector Local)
  | Preempt (Guard Local) (Selector Local) (Selector Local)
  | Participate (Key 'Site) (Guard Local)
  | Assert (Guard Local) Assertion
data Assertion = FireWhenEnabled Owner | NoImplicitConditions Owner
               | CanScheduleFirst Owner | MutuallyExclusive (Selector Local)
               | ConflictFree (Selector Local)

-- Selected profiles refer to complete contracts and a single valuation.
data Selection = Selection (Key 'Profile) (Map (Key 'Parameter) Integer)
-- Clock displacement and within-clock rank. A rank is local to one
-- decision context. Missing comparisons do not impose global priority.
data Cut = Cut Integer Integer deriving (Eq, Ord, Show)

-- A selected owner or child call has a fixed clock offset at each named
-- landmark relative to its own accept. A rank may vary by decision.
data Frame = Frame
  { publishAfter :: Natural
  , offsets      :: Map Role Integer  -- other fixed landmarks. Accept is zero.
  }
data Invocation = Invocation
  { caller       :: Owner
  , destination  :: (Key 'Child, Port)
  , participating :: Guard Local
  , launchAfter  :: Natural
  , callFrame    :: Frame
  }

-- Preserve the source value identity, even if physical lifetime moves.
-- Concrete wires, storage allocation and shadow metadata are not fields.
data Origin = FromSource (Key 'Value) | FromResult (Key 'Site)
  deriving (Eq, Ord, Show)
data Route = Route
  { origin       :: Origin
  , consumer     :: Local
  , use          :: Key 'Value
  , needed       :: Guard Local
  }

-- Static fixes the tie order, while grants may still depend on readiness
-- and private state. ByView permits a tie choice per declared observation.
data Control = Static [(Owner, Owner)] (Key 'Policy)
             | ByView (Key 'View) (Key 'Policy)

-- Semantic interface of a resolved local policy. It is kept outside the
-- serializable schedule. A transition sees only the current observation.
-- It can be called multiple times in a clock at causally ordered cuts.
data PolicyBody state observation = PolicyBody
  { initialState :: state
  , decide       :: state -> observation -> (Commitments, state)
  }

-- Slots in a contract are binders. The IDs below are fresh identities
-- of actual launches and can survive across controller transitions.
data Live = LiveOwner (Key 'OwnerId) | LiveCall (Key 'OccurrenceId)
  deriving (Eq, Ord, Show)
data Commitments = Commitments
  { startOwners  :: [(Key 'OwnerId, Owner)]
  , performCalls :: [(Key 'OccurrenceId, Key 'Site, Key 'OwnerId)]
  , eventCuts    :: Map (Live, Role) Cut
  , precedences  :: [(Key 'OwnerId, Key 'OwnerId)]
  }
