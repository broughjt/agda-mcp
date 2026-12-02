{-# LANGUAGE OverloadedStrings #-}

module AgdaMCP.Model (
  -- Goals
  GoalId (..),
  Goal (..),
  GoalShape (..),
  HiddenMetavariable (..),
  MetasReport (..),
  ContextEntry (..),
  GoalReport (..),
  Normalization (..),
  ComputeMode (..),
  Have (..),
  -- Give family
  GiveAction (..),
  -- Make case
  MakeCaseVariant (..),
  -- Command error sums
  NoLoadedFile (..),
  GiveError (..),
  GoalError (..),
  IntroError (..),
  -- Errors/warnings
  Error (..),
  Warning (..),
  NonFatalError (..),
  -- Positions
  Position (..),
  Span (..),
  spanLength,
  spanText,
) where

import Data.Text (Text)
import Data.Text qualified as Text

-- Goals

{- | The identifier assigned to interactive goals (i.e. the @n@ in @?n@, Agda's
| @InteractionId@).
-}
newtype GoalId = GoalId Int
  deriving (Eq, Ord, Show)

data Goal = Goal
  { goalId :: GoalId
  , goalSpan :: Span
  , goalShape :: GoalShape
  }
  deriving (Eq, Show)

{- | A goal or hidden metavariable is either has a type or is a sort. See the
comment above @extractGoal@ in "AgdaMCP.Interaction.Extract" for why these are the
only two possibilities.
-}
data GoalShape
  = GoalOfType Text
  | GoalSort
  deriving (Eq, Show)

data HiddenMetavariable = HiddenMetavariable
  { hiddenMetavariableName :: Text
  , hiddenMetavariableSpan :: Maybe Span
  , hiddenMetavariableShape :: GoalShape
  }
  deriving (Eq, Show)

-- Agda hands this to @display_info@ as @Info_AllGoalsWarnings@ (InteractionTop.hs).

-- | The payload of @Cmd_metas@.
data MetasReport = MetasReport
  { metasReportGoals :: [Goal]
  -- ^ The visible metavariables, in file-position order.
  , metasReportHiddenMetavariables :: [HiddenMetavariable]
  -- ^ The hidden (unsolved, non-interaction) metavariables.
  , metasReportWarnings :: [Warning]
  , metasReportNonFatalErrors :: [NonFatalError]
  }
  deriving (Eq, Show)

{- Relevant Agda code:

  * @ResponseContextEntry@ Interaction/Response/Base.hs
  * @ArgInfo@ Syntax/Common.hs
  * the @Info_Context@ of @lispifyDisplayInfo@ Interaction/EmacsTop.hs
  * @prettyResponseContext@ Interaction/EmacsTop.hs
  * @encodeTCM@ for @ResponseContextEntry@ Interaction/JSONTop.hs

The Emacs frontend uses the original name, the reified name, and whether the
original name is in scope to render the binding, in one of three forms:

@
x : Nat        (when original == reified)
x = x₁ : Nat   (when original != reified and the original is in scope)
x₁ : Nat       (otherwise, i.e. when the original is not in scope)
@

For example, in @f x = λ x → {!!}@ the inner @x@ renders in the first form and
the shadowed outer @x@ in the second. The third form arises for
machine-generated binders (e.g. variables generated in a fresh case split).

The reified-in-scope flag is used to append a "not in scope" modifier in
parentheses. The shadowed outer @x@ would render as:

@
x = x₁ : Nat   (not in scope)
@

For something like @g = let longname = zero; v = suc zero in {!!}@, Emacs uses
the let-binding value to render:

@
longname : Nat
longname = zero
v : Nat
v = suc longname
@

There is a bunch of extra information in the @ArgInfo@ record attached to
@respType@ in @ResponseContextEntry@. A bunch of that information is not used in
the Emacs @prettyResponseContext@ renderer, so we leave it out. Examining
@prettyResponseContext@ closely, it renders:

  * cohesion
  * polarity
  * erased
  * relevance
  * is instance

These are the other fields we include here, even though I don't understand what
they do besides "is instance".
-}

-- | Extracted version of @ResponseContextEntry@.
data ContextEntry = ContextEntry
  { contextEntryOriginalName :: Text
  {- ^ The user's name for the binding (@respOrigName@ in
  @ResponseContextEntry@).
  -}
  , contextEntryReifiedName :: Text
  {- ^ The user's original name for the binding, unless that name is shadowed in
  the scope of the goal, in which case the first free variant (@x₁@, @x₂@, etc.).
  -}
  , contextEntryOriginalInScope :: Bool
  -- ^ Whether the original name is in scope.
  , contextEntryReifiedInScope :: Bool
  {- ^ Whether the reified name is in scope (@respInScope@ in
  @ResponseContextEntry@).
  -}
  , contextEntryType :: Text
  {- ^ The type of the binding (at the requested normalization, @respType@ in
  @ResponseContextEntry@).
  -}
  , contextEntryLetValue :: Maybe Text
  {- ^ The value when this is a let binding (@respLetValue@ in
  @ResponseContextEntry@)
  -}
  , contextEntryIsInstance :: Bool
  -- ^ Whether the variable is considered by instance search.
  , contextEntryCohesion :: Maybe Text
  , contextEntryPolarity :: Maybe Text
  , contextEntryErased :: Bool
  , contextEntryRelevance :: Maybe Text
  -- I don't understand what these last four are for but they are here for
  -- completeness. I think they all arise from some of the more exotic type
  -- theory features Agda supports, but I haven't used any of these features
  -- yet.
  }
  deriving (Eq, Show)

-- Collected in @cmd_goal_type_context_and@ (InteractionTop.hs). Note the goal
-- type is not part of @Goal_GoalType@. Both frontends re-query it at render
-- time via @typeOfMeta@ (@prettyTypeOfMeta@, EmacsTop.hs / JSONTop.hs). Because
-- we are explicitly trying to avoid giving access to state in the
-- request/response types, we have an explicit @GoalShape@ field for it.

{- | Extracted version of @Goal_GoalType@ used by the @Cmd_goal_type_context*@
family of commands.
-}
data GoalReport = GoalReport
  { goalReportShape :: GoalShape
  -- ^ The goal type from @typeOfMeta@ at the requested normalization.
  , goalReportBoundary :: [Text]
  -- ^ The boundary faces from @getIPBoundary@. Empty for a non-cubical goal.
  , goalReportContext :: [ContextEntry]
  -- ^ The goal's context from @getResponseContext@.
  , goalReportConstraints :: [Text]
  -- ^ Constraints mentioning this goal's metavariable from @getConstraintsMentioning@.
  }
  deriving (Eq, Show)

-- | The degree to which to normalize a term (Agda's @Rewrite@).
data Normalization
  = AsIs
  | Instantiated
  | HeadNormal
  | Simplified
  | Normalized
  deriving (Eq, Ord, Show, Enum, Bounded)

{- | The mode with which to compute a term (Agda's @ComputeMode@). The
@UseShowInstance@ is left out here because it just takes the input and
textually wraps it in @"show (" ++ s ++ ")", and it is probably better to
just let agents do that explicitly when they want it.
-}
data ComputeMode
  = DefaultCompute
  | HeadCompute
  | IgnoreAbstract
  deriving (Eq, Show, Enum, Bounded)

{- | The "Have:" part of the goal display (EmacsTop.hs), consisting of
the inferred type of the user's expression and its boundary faces.
-}
data Have = Have
  { haveType :: Text
  , haveBoundary :: [Text]
  }
  deriving (Eq, Show)

-- See @runCommandMWithLoadedFile@
data NoLoadedFile = NoLoadedFile
  deriving (Eq, Show)

-- | How a goal/context command can fail.
data GoalError
  = GoalUnknownId GoalId
  | GoalFailed Error
  deriving (Eq, Show)

-- Give

{- | Directions for how to place to modify a hole once a
| give/refine/intro/give-elaborate command succeeds.

Mirrors @GiveResult@ (Response/Base.hs) and exists because
@GiveResult@ has no `Eq` or `Show` instances.
-}
data GiveAction
  = {- | Keep the user's own expression text. The `Bool` says whether the
    expression should be parenthesized.
    -}
    GiveVerbatim Bool
  | {- | Use the following computed version in place of the user's submitted
    expression.
    -}
    GiveComputed Text
  deriving (Eq, Show)

-- | How a give/refine/give-elaborate command can fail.
data GiveError
  = -- | A non-existent interaction id.
    GiveUnknownId GoalId
  | {- | Any other `TCErr`. For example, a parse error, @CannotGive@,
    @CannotRefine@, or an ill-typed expression. The `Span` is the hole the
    command was filling.
    -}
    GiveFailed Span Error
  deriving (Eq, Show)

-- Make case

{- | Mirrors Agda's @MakeCaseVariant@. We reproduce this because Agda's has no
`Eq`/`Show` instances (same with @GiveAction@).
-}
data MakeCaseVariant
  = -- | An ordinary function definition, whose clauses are written one per line.
    MakeCaseFunction
  | {- | A pattern-matching lambda, whose clauses are written inside @λ { ... }@
    separated by @;@.
    -}
    MakeCaseExtendedLambda
  deriving (Eq, Show)

-- This is a superset of @GiveError@, since @introTactic@ runs before any give
-- and can conclude that no constructor/lambda applies (@Info_Intro_NotFound@)
-- or that several do (@Info_Intro_ConstructorUnknown@).

-- | Ways in which an intro command can fail.
data IntroError
  = IntroUnknownId GoalId
  | IntroFailed Span Error
  | IntroNotFound Span
  | IntroAmbiguous Span [Text]
  deriving (Eq, Show)

-- Generic errors

data Error = Error
  { errorMessage :: Text
  , errorPathSpan :: Maybe (FilePath, Span)
  , errorWarnings :: [Warning]
  }
  deriving (Eq, Show)

newtype Warning = Warning (Maybe (FilePath, Span), Text)
  deriving (Eq, Show)

newtype NonFatalError = NonFatalError (Maybe (FilePath, Span), Text)
  deriving (Eq, Show)

-- Positions and Spans

{- | A position in a loaded file, consisting of a zero-based offset into the
normalized source text and one-based line/column.
-}
data Position = Position
  { positionOffset :: Int
  , positionLine :: Int
  , positionColumn :: Int
  }
  deriving (Eq, Show)

{- | A contiguous part of the loaded file with start inclusive and end
exclusive.
-}
data Span = Span
  { spanStart :: Position
  , spanEnd :: Position
  }
  deriving (Eq, Show)

{- | Obtain the text under a span. The argument must be the source text as Agda
read it (@readTextFile@, with line endings normalized to LF), since
@positionOffset@ counts code points of exactly that text.
-}
spanText :: Text -> Span -> Text
spanText t s =
  Text.take
    (spanLength s)
    (Text.drop (positionOffset (spanStart s)) t)

spanLength :: Span -> Int
spanLength s = positionOffset (spanEnd s) - positionOffset (spanStart s)
