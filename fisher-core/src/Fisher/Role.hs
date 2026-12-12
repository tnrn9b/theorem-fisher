{-# LANGUAGE DataKinds #-}

-- | Provenance types. A model's reply is a @'Said' r@, tagged with the role
-- @r@ that said it; it reaches a prompt only through 'toPrompt' (no
-- instance for the judge) and lesson evidence only through 'candidate'
-- (redacted, then sanitised). Every other piece of a prompt is a
-- 'PromptPart' made by a constructor that names where its text came from.
module Fisher.Role
  ( -- * Roles
    Role (..)
  , roleName
  , parseRoleName
  , KnownRole (..)
    -- * What a role said
  , Said
  , saidText
  , worker
    -- * Prompt parts
  , PromptPart
  , partText
  , static
  , user
  , source
  , tool
  , parts
  , oneLinePart
  , Prompt
  , Promptable (..)
  , CanTask
  , CanProposeIdea
    -- * Lesson candidates
  , Candidate
  , candidate
  , template
  , candidateText
  ) where

import Data.Proxy (Proxy)
import Data.Text (Text)
import qualified Data.Text as T

import Fisher.Lessons.File (sanitiseLesson)
import Fisher.Redact (redactSensitiveText)
import Fisher.Role.Internal (PromptPart (..), Role (..), Said (..), said', untilStable)
import Fisher.Role.Part (oneLinePart, partText, parts, source, static, tool, user)

-- | The run log's spelling of a role.
roleName :: Role -> Text
roleName = \case
  Worker -> "worker"
  Planner -> "planner"
  Verifier -> "verifier"
  Judge -> "judge"
  Coordinator -> "coordinator"
  Helper -> "helper"
  Retriever -> "retriever"
  Summarizer -> "summarizer"

-- | Exact inverse of 'roleName'.
parseRoleName :: Text -> Maybe Role
parseRoleName = \case
  "worker" -> Just Worker
  "planner" -> Just Planner
  "verifier" -> Just Verifier
  "judge" -> Just Judge
  "coordinator" -> Just Coordinator
  "helper" -> Just Helper
  "retriever" -> Just Retriever
  "summarizer" -> Just Summarizer
  _ -> Nothing

-- | The 'Role' value of a promoted role.
class KnownRole (r :: Role) where
  roleVal :: Proxy r -> Role

instance KnownRole 'Worker where roleVal _ = Worker
instance KnownRole 'Planner where roleVal _ = Planner
instance KnownRole 'Verifier where roleVal _ = Verifier
instance KnownRole 'Judge where roleVal _ = Judge
instance KnownRole 'Coordinator where roleVal _ = Coordinator
instance KnownRole 'Helper where roleVal _ = Helper
instance KnownRole 'Retriever where roleVal _ = Retriever
instance KnownRole 'Summarizer where roleVal _ = Summarizer

-- | A worker's reply as a backend returned it (the search's attempt
-- results, which do not come from an agent call).
worker :: Text -> Said 'Worker
worker = said'

-- | A conversation: each message's role (@"system"@, @"user"@ or
-- @"assistant"@) and its text.
type Prompt = [(Text, PromptPart)]

-- | The roles whose replies may be put into a prompt. There is no default
-- method, so every instance has to say how it puts a reply into a prompt.
-- The 'Judge instance is deliberately absent: a judge's text reaches a
-- prompt only as a 'Candidate', through the lessons gate ('candidate',
-- which redacts and sanitises it), never directly. The class is sealed:
-- its superclass 'Sealed' is not exported, so an instance written outside
-- this module (an orphan @Promptable 'Judge@) does not compile.
class Sealed r => Promptable (r :: Role) where
  toPrompt :: Said r -> PromptPart

-- | The roles that may have a 'Promptable' instance; not exported.
class Sealed (r :: Role)

instance Sealed 'Worker
instance Sealed 'Planner
instance Sealed 'Verifier
instance Sealed 'Coordinator
instance Sealed 'Helper
instance Sealed 'Retriever
instance Sealed 'Summarizer

instance Promptable 'Worker where toPrompt = PromptPart . saidText
instance Promptable 'Planner where toPrompt = PromptPart . saidText
instance Promptable 'Verifier where toPrompt = PromptPart . saidText
instance Promptable 'Coordinator where toPrompt = PromptPart . saidText
instance Promptable 'Helper where toPrompt = PromptPart . saidText
instance Promptable 'Retriever where toPrompt = PromptPart . saidText
instance Promptable 'Summarizer where toPrompt = PromptPart . saidText

-- | The roles that may dispatch or manage sub-tasks. Sealed: its
-- superclass 'SealedTask' is not exported, so an instance written outside
-- this module (an orphan @CanTask 'Judge@) does not compile.
class SealedTask r => CanTask (r :: Role)

-- | The roles that may have a 'CanTask' instance; not exported.
class SealedTask (r :: Role)

instance SealedTask 'Coordinator

instance CanTask 'Coordinator

-- | The roles that may propose ideas or proof plans. Sealed: its
-- superclass 'SealedIdea' is not exported, so an instance written outside
-- this module does not compile.
class SealedIdea r => CanProposeIdea (r :: Role)

-- | The roles that may have a 'CanProposeIdea' instance; not exported.
class SealedIdea (r :: Role)

instance SealedIdea 'Coordinator
instance SealedIdea 'Planner
instance SealedIdea 'Worker

instance CanProposeIdea 'Coordinator
instance CanProposeIdea 'Planner
instance CanProposeIdea 'Worker

-- | Text that may become a lesson.
newtype Candidate = Candidate Text deriving (Eq, Show)

-- | A reply as lesson evidence: redacted, then sanitised; 'Nothing' when
-- the sanitiser refuses it or nothing is left.
candidate :: Said r -> Maybe Candidate
candidate = checked . saidText

-- | A rule lesson rendered from the lesson templates, checked as a reply
-- is ('candidate'), so every 'Candidate' has passed the gate.
template :: Text -> Maybe Candidate
template = checked

-- The gate: redacted to a fixpoint, then sanitised; 'Nothing' when the
-- redaction does not settle, the sanitiser refuses it or nothing is left.
checked :: Text -> Maybe Candidate
checked raw = do
  redacted <- redactFixpoint raw
  if T.null (T.strip redacted) then Nothing else Candidate <$> sanitiseLesson redacted

-- 'redactSensitiveText' is not idempotent: its env-assignment and JSON
-- field patterns match their own masks again (@TOKEN=abcdef...0123@, a
-- long token's mask, is itself a short token and becomes @TOKEN=***@), so
-- one pass can leave a token's first 6 and last 4 characters in a lesson.
-- Redact until the text stops changing, at most 3 passes; a text a fourth
-- pass would still change gives 'Nothing' (fail closed), so no partly
-- redacted text becomes a lesson.
redactFixpoint :: Text -> Maybe Text
redactFixpoint = untilStable 3 redactSensitiveText

candidateText :: Candidate -> Text
candidateText (Candidate t) = t
