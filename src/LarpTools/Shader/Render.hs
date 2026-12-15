{- | @shader info@'s output: text for a person (at most 80 columns of
printable ASCII, which the owner's terminal font has) and the whole typed
report as JSON. Programs asked for by hash get a block each; @--all@ gets
a summary by stage, the largest worst cases and the changes.
-}
module LarpTools.Shader.Render
    ( renderInfo
    , infoJson
    , showCount
    , commas
    ) where

import Data.Aeson (Value, object, (.=))
import Data.List (sortOn)
import Data.Maybe (isJust, mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Numeric (showHex)
import Numeric.Natural (Natural)

import Data.Text qualified as T

import LarpTools.Cpu (Placement (..), Why (..), describePlacement)
import LarpTools.Cpu.CoreChoice (renderCpuSet)
import LarpTools.Forge.Types (renderSha)
import LarpTools.Shader.Info (Change (..), InfoReport (..), ProgramReport (..), Revision (..), Side (..))
import LarpTools.Shader.ProgramHash (renderProgramHash)
import LarpTools.Shader.Protocol
    ( AdapterRun (..)
    , CapKind (..)
    , Count (..)
    , Hello (..)
    , LoopFact (..)
    , Loops (..)
    , ProgramInfo (..)
    , Replaced (..)
    , RuleHit (..)
    , StageLimits (..)
    , Translation (..)
    , programFields
    , resultJson
    , settingsJson
    , stageWord
    , translationJson
    )
import LarpTools.Shader.Settings (renderSettings)
import LarpTools.Styled (Emphasis (..), Styled, emphasise, plain, styledLength, styledLines)
import LarpTools.Terminal (fitLine)


-- | The report as text; a change against the base is marked as what to
-- look at.
renderInfo :: InfoReport -> Styled
renderInfo r =
    styledLines $
        concatMap fitLine $
            map plain (headerLines r)
                <> if r.everything then summary r else concatMap (programBlock r) r.programs <> map plain (missingLines r)


------------------------------------------------------------------------
-- The header

headerLines :: InfoReport -> [Text]
headerLines r =
    [ "rev    " <> side r.rev
    ]
        <> maybe [] (\b -> ["base   " <> side b]) r.base
        <> [ "file   " <> T.pack r.shaders
           , "set    " <> renderSettings r.settings
           , "limits pixel "
                <> num h.limits.pixel
                <> ", vertex and mesh "
                <> num h.limits.vertexMesh
                <> ", compute "
                <> num h.limits.compute
                <> "; "
                <> maybe "no loop budget" (\b -> "loop budget " <> num b) h.loopBudget
                <> if h.countedLoops then "" else "; no counted loops"
           , "cores  " <> describePlacement r.placement
           ]
  where
    h = r.rev.run.hello
    side s =
        s.revision.asked
            <> " "
            <> T.take 8 (renderSha s.revision.commit)
            <> if s.built then " (adapter built)" else " (adapter cached)"


------------------------------------------------------------------------
-- One block per program

programBlock :: InfoReport -> ProgramReport -> [Styled]
programBlock r pr =
    [ ""
    , plain $ renderProgramHash p.hash <> "  " <> stageWord p.stage <> "  " <> translationText p.translation
    ]
        <> map (plain . ("  name  " <>)) (if null p.names then ["(none in the file)"] else p.names)
        <> maybe [] (\(change, _) -> ["  base  " <> changeText change]) pr.against
        <> [plain $ "  replaced  " <> maybe "no" replacedText p.replaced]
        <> [plain $ "  rules  " <> if null p.rules then "none" else T.intercalate ", " (map ruleText p.rules)]
        <> map plain (loopLines r.rev.run.hello p.loops)
  where
    p = pr.program


translationText :: Either Text Translation -> Text
translationText = \case
    Right t -> "translates: " <> commas t.dxilBytes <> " B, sha256 " <> T.take 16 t.dxilSha256
    Left why -> "does not translate: " <> why


changeText :: Change -> Styled
changeText = \case
    Unchanged -> "unchanged"
    Changed -> changed
    NowFails -> changed <> ": translated in the base, fails now"
    NowTranslates -> changed <> ": failed in the base, translates now"
    FailsInBoth -> "fails in both"
  where
    changed = emphasise Focus "CHANGED"


replacedText :: Replaced -> Text
replacedText rep =
    "shaders/replace/" <> rep.file <> (if rep.views then " +views" else "") <> (if rep.interface then " +interface" else "")


ruleText :: RuleHit -> Text
ruleText h = h.table <> maybe "" (" " <>) h.rule


loopLines :: Hello -> Either Text Loops -> [Text]
loopLines h = \case
    Left why -> ["  loops  unknown: " <> why]
    Right l
        | null l.each -> ["  loops  none"] <> budgetLine l
        | otherwise ->
            [ "  loops  "
                <> num (length l.each)
                <> ", nested "
                <> num (1 + maximum (map (.depth) l.each))
                <> " deep; worst nest "
                <> showCount l.worstCase
                <> " a lane, all loops "
                <> showCount l.allLoops
            ]
                <> budgetLine l
                <> ["    header      offset   cap      by     chain"]
                <> map loopRow l.each
  where
    budgetLine l = case (l.budgeted, h.loopBudget) of
        (Just True, Just b) -> ["  budget applies: " <> num b <> " back edges a thread in all"]
        (Just False, Just _) -> ["  budget does not apply"]
        _ -> []
    loopRow f =
        "    "
            <> pad 12 (T.replicate (2 * fromIntegral f.depth) " " <> "b" <> num f.header)
            <> pad 9 ("0x" <> T.pack (showHex f.offset ""))
            <> pad 9 (num f.cap)
            <> pad 7 (case f.cappedBy of ByCount -> "count"; ByLimit -> "limit")
            <> showCount f.chain


missingLines :: InfoReport -> [Text]
missingLines r = case r.missing of
    [] -> []
    hs -> "" : [renderProgramHash h <> "  not in the shader file" | h <- hs]


------------------------------------------------------------------------
-- The summary of every program

summary :: InfoReport -> [Styled]
summary r =
    map
        plain
        ( [ ""
          , "programs  "
                <> commas (fromIntegral $ length r.programs)
                <> " (distinct containers in the file: "
                <> commas r.rev.run.containers
                <> ")"
          , ""
          , row ["stage", "programs", "transl", "loops", "nested", "budget", "replaced", "rules", "changed"]
          , "  (transl: they translate; loops: with loops; nested: with a loop in a loop;"
          , "  budget: the loop budget applies; rules: a rule by hash names them)"
          ]
            <> map stageRow [minBound .. maxBound]
            <> [stageRowOf "all" r.programs]
        )
        <> worst
        <> changes
  where
    row = \case
        first : rest -> T.stripEnd $ pad 8 first <> T.concat (map (lpad 8) rest)
        [] -> ""
    stageRow s = stageRowOf (stageWord s) [pr | pr <- r.programs, pr.program.stage == s]
    hasBudget = isJust r.rev.run.hello.loopBudget
    stageRowOf name prs =
        row
            [ name
            , count (const True)
            , count (either (const False) (const True) . (.translation))
            , count (loopsWith (not . null . (.each)))
            , count (loopsWith (any ((> 0) . (.depth)) . (.each)))
            , if hasBudget then count (loopsWith ((== Just True) . (.budgeted))) else "-"
            , count (isJust . (.replaced))
            , count (not . null . (.rules))
            , maybe "-" (const $ num $ length [() | pr <- prs, maybe False (changed . fst) pr.against]) r.base
            ]
      where
        count f = num $ length $ filter (f . (.program)) prs
        loopsWith f p = either (const False) f p.loops
    changed c = c /= Unchanged && c /= FailsInBoth
    worst =
        let ranked = take 10 $ sortOn (\(c, _) -> Down (c.saturated, c.value)) $ mapMaybe worstOf r.programs
         in if null ranked
                then []
                else "" : "worst nests a lane (the ten largest):" : concat [programLines (plain $ showCount c) p | (c, p) <- ranked]
    worstOf pr = case pr.program.loops of
        Right l | not (null l.each) -> Just (l.worstCase, pr.program)
        _ -> Nothing
    changes = case r.base of
        Nothing -> []
        Just b ->
            let moved = [(c, pr.program) | pr <- r.programs, Just (c, _) <- [pr.against], changed c]
             in [ ""
                , plain $
                    "against "
                        <> b.revision.asked
                        <> ": "
                        <> num (length moved)
                        <> " changed"
                        <> byStage moved
                ]
                    <> if length moved <= 20
                        then concat [programLines (emphasise Focus $ changeWord c) p | (c, p) <- moved]
                        else ["(--json lists them)"]
    byStage moved =
        let counts = [(s, length [() | (_, p) <- moved, p.stage == s]) | s <- [minBound .. maxBound]]
            said = [stageWord s <> " " <> num n | (s, n) <- counts, n > 0]
         in if null said then "" else " (" <> T.intercalate ", " said <> ")"
    changeWord = \case
        Changed -> "changed"
        NowFails -> "fails"
        NowTranslates -> "now ok"
        other -> T.toLower $ T.pack $ show other
    programLines label p =
        ("  " <> padStyled 8 label <> plain (renderProgramHash p.hash <> "  " <> stageWord p.stage))
            : [plain $ "          " <> n | n <- take 1 p.names]


------------------------------------------------------------------------
-- Text helpers

num :: (Show a) => a -> Text
num = T.pack . show


-- | A whole number with commas between thousands.
commas :: Natural -> Text
commas n = T.reverse $ T.intercalate "," $ T.chunksOf 3 $ T.reverse $ T.pack $ show n


-- | A count for a person: as is below 100,000, else one decimal and a
-- power of ten (@5.0e7@); past the largest, @>1.8e19@.
showCount :: Count -> Text
showCount c
    | c.saturated = ">" <> showCount c {saturated = False}
    | c.value < 100000 = T.pack $ show c.value
    | otherwise =
        let e = length (show c.value) - 1
            tenths = (c.value + 5 * 10 ^ (e - 2)) `div` 10 ^ (e - 1)
            (e', t) = if tenths >= 100 then (e + 1, 10) else (e, tenths)
         in T.pack $ show (t `div` 10) <> "." <> show (t `mod` 10) <> "e" <> show e'


-- | Left-aligned in a column of this width, with a space after at least.
pad :: Int -> Text -> Text
pad width t = t <> T.replicate (max 1 $ width - T.length t) " "


-- | 'pad', marks kept.
padStyled :: Int -> Styled -> Styled
padStyled width t = t <> plain (T.replicate (max 1 $ width - styledLength t) " ")


-- | Right-aligned in a column of this width, with a space before at least.
lpad :: Int -> Text -> Text
lpad width t = T.replicate (max 1 $ width - T.length t) " " <> t


------------------------------------------------------------------------
-- JSON

-- | The whole report.
infoJson :: InfoReport -> Value
infoJson r =
    object
        [ "rev" .= sideJson r.rev
        , "base" .= fmap sideJson r.base
        , "shaders" .= r.shaders
        , "settings" .= settingsJson r.settings
        , "limits" .= object ["pixel" .= h.limits.pixel, "vertex_mesh" .= h.limits.vertexMesh, "compute" .= h.limits.compute]
        , "loop_budget" .= h.loopBudget
        , "counted_loops" .= h.countedLoops
        , "placement" .= placementJson r.placement
        , "programs" .= map programJson r.programs
        , "missing" .= map renderProgramHash r.missing
        , "containers" .= r.rev.run.containers
        ]
  where
    h = r.rev.run.hello
    sideJson s = object ["asked" .= s.revision.asked, "commit" .= renderSha s.revision.commit, "adapter_built" .= s.built]
    placementJson p =
        object
            [ "cpus" .= fmap renderCpuSet p.cpus
            , "nice" .= p.niceness
            , "jobs" .= p.jobs
            , "why" .= case p.why of
                Asked -> "asked" :: Text
                ForTheGame -> "the game is running"
                Unknown reason -> reason
                NoGame -> "the game is not running"
            ]
    programJson pr =
        object $
            programFields pr.program
                <> [ "base"
                        .= fmap
                            ( \(c, old) ->
                                object
                                    [ "change" .= changeJson c
                                    , "translation" .= resultJson translationJson old.translation
                                    ]
                            )
                            pr.against
                   ]
    changeJson = \case
        Unchanged -> "unchanged" :: Text
        Changed -> "changed"
        NowFails -> "now-fails"
        NowTranslates -> "now-translates"
        FailsInBoth -> "fails-in-both"
