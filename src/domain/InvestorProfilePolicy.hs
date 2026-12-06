-- | The investor profile is required: a user must have one, assessed within the
-- last year, before recording new information (assets, debts, valuations, expenses).
module InvestorProfilePolicy
  ( Standing (..),
    reviewDueAt,
    standing,
  )
where

import Data.Time (UTCTime (..), addGregorianYearsClip)

-- | Where the user stands with the requirement.
data Standing
  = -- | Never assessed.
    Missing
  | -- | Assessed, but the review date (carried) has passed.
    Expired UTCTime
  | -- | Assessed within the year; review due on the date carried.
    Current UTCTime
  deriving stock (Show, Eq)

-- | One calendar year after the last assessment (29 February → 28 February).
reviewDueAt :: UTCTime -> UTCTime
reviewDueAt t = t {utctDay = addGregorianYearsClip 1 (utctDay t)}

-- | @standing now lastAssessedAt@.
standing :: UTCTime -> Maybe UTCTime -> Standing
standing _ Nothing = Missing
standing now (Just assessed)
  | now >= due = Expired due
  | otherwise = Current due
  where
    due = reviewDueAt assessed
