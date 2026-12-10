{- | Which CPUs a run may take, as @--cores@ and the config's @[cpu]
default@ say it: the policy (@auto@), every core, the efficiency cores, or
a list of CPUs. A 'CpuSet' is sorted with each CPU once; only its parser
and 'cpusBelow' make one.
-}
module LarpTools.Cpu.CoreChoice
    ( CoreChoice (..)
    , parseCoreChoice
    , renderCoreChoice
    , CpuSet
    , parseCpuSet
    , renderCpuSet
    , cpusBelow
    , cpuCount
    ) where

import Data.Char (isDigit)
import Data.List (nub, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Numeric.Natural (Natural)

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T


-- | Which CPUs to take.
data CoreChoice
    = -- | The policy: the efficiency cores at the lowest priority while the
      -- game runs (or when that cannot be told), every core otherwise.
      AutoCores
    | AllCores
    | -- | The efficiency cores, at the lowest priority.
      EfficiencyCores
    | -- | These CPUs, at the normal priority.
      TheseCpus CpuSet
    deriving stock (Eq, Show)


-- | CPU numbers, sorted, each once.
newtype CpuSet = CpuSet (NonEmpty Natural)
    deriving stock (Eq, Show)


-- | @auto@, @all@, @e@, or a CPU list.
parseCoreChoice :: Text -> Either Text CoreChoice
parseCoreChoice = \case
    "auto" -> Right AutoCores
    "all" -> Right AllCores
    "e" -> Right EfficiencyCores
    other -> either (Left . (("auto, all, e or a CPU list such as 0-7,16, not " <> other <> ": ") <>)) (Right . TheseCpus) $ parseCpuSet other


-- | As 'parseCoreChoice' reads it.
renderCoreChoice :: CoreChoice -> Text
renderCoreChoice = \case
    AutoCores -> "auto"
    AllCores -> "all"
    EfficiencyCores -> "e"
    TheseCpus set -> renderCpuSet set


-- | A list as @taskset -c@ and sysfs write it: numbers and ranges
-- (@16-31@), separated by commas.
parseCpuSet :: Text -> Either Text CpuSet
parseCpuSet raw = do
    parts <- traverse part $ T.splitOn "," $ T.strip raw
    case NE.nonEmpty $ nub $ sort $ concat parts of
        Just set -> Right $ CpuSet set
        Nothing -> Left "no CPU"
  where
    part p = case T.splitOn "-" p of
        [n] -> pure <$> number n
        [a, b] -> do
            (lo, hi) <- (,) <$> number a <*> number b
            if lo <= hi then Right [lo .. hi] else Left $ "a range from high to low: " <> p
        _ -> Left $ "not a CPU or a range: " <> p
    number t
        | not (T.null t) && T.all isDigit t && T.length t <= 5 = Right $ read $ T.unpack t
        | otherwise = Left $ "not a CPU number: " <> t


-- | Ranges where the numbers run on: @0-7,16,18-19@.
renderCpuSet :: CpuSet -> Text
renderCpuSet (CpuSet set) = T.intercalate "," $ map range $ runs $ NE.toList set
  where
    runs = foldr step []
    step n ((lo, hi) : rest) | n + 1 == lo = (n, hi) : rest
    step n acc = (n, n) : acc
    range (lo, hi)
        | lo == hi = tshow lo
        | otherwise = tshow lo <> "-" <> tshow hi
    tshow = T.pack . show


-- | CPUs @0@ to @n - 1@ (at least CPU 0).
cpusBelow :: Natural -> CpuSet
cpusBelow n = CpuSet $ 0 :| [1 .. max 1 n - 1]


-- | How many CPUs the set holds.
cpuCount :: CpuSet -> Natural
cpuCount (CpuSet set) = fromIntegral $ length set
