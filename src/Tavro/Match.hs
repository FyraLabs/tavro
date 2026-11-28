-- | matching text against a compiled template.
--
-- Spdx-Java-Library's CompareTemplateOutputHandler walks the template tree
-- greedily: each var or optional looks ahead for the next 15 tokens of
-- normal text and commits to the first place they line up. that's fast but
-- can commit to the wrong place, like a var whose next words also show up
-- inside it.
--
-- here the template becomes a little program over tokens (literal, var,
-- split, jump) and the search tries every way through it, backtracking
-- with a visited set of (instruction, token) pairs, so no pair is explored
-- twice. a var can end at any token boundary its regex allows, but when a
-- literal follows it only the boundaries where that literal shows up are
-- worth trying, which keeps the search close to linear on real licenses
module Tavro.Match
  ( Matcher,
    Subject,
    Mode (..),
    Result (..),
    compileMatcher,
    matcherWarnings,
    matcherRequired,
    subject,
    subjectKeys,
    subjectText,
    subjectTokens,
    subjectSize,
    lineOfToken,
    run,
    expectedAt,
  )
where

import Data.Containers.ListUtils (nubOrd)
import Data.IntSet qualified as IS
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Data.Vector.Unboxed qualified as VU
import Tavro.Regex (Regex)
import Tavro.Regex qualified as Re
import Tavro.Template
import Tavro.Text

data Instr
  = ILit !Text
  | -- | name, regex
    IVar !Text !Regex
  | -- | try the first target, then the second
    ISplit !Int !Int
  | IJmp !Int
  | IDone

data Matcher = Matcher
  { mProg :: V.Vector Instr,
    -- | keys every match has to contain: the literals outside optionals
    mRequired :: [Text],
    -- | the pc of the first required literal, where a search inside a
    -- larger text can start
    mAnchor :: Maybe Int,
    mWarnings :: [Text]
  }

matcherWarnings :: Matcher -> [Text]
matcherWarnings = mWarnings

matcherRequired :: Matcher -> [Text]
matcherRequired = mRequired

compileMatcher :: [Node] -> Matcher
compileMatcher nodes =
  Matcher
    { mProg = V.fromList (code <> [IDone]),
      mRequired = nubOrd [k | ILit k <- topLevel],
      mAnchor = case [pc | (pc, ILit _, True) <- zip3 [0 ..] code topFlags] of
        pc : _ -> Just pc
        [] -> Nothing,
      mWarnings = warnings
    }
  where
    (code, warnings, topFlags) = genSeq 0 True nodes
    topLevel = [i | (i, True) <- zip code topFlags]

-- | the instructions for a sequence starting at pc, any warnings, and for
-- each instruction whether it's outside every choice
genSeq :: Int -> Bool -> [Node] -> ([Instr], [Text], [Bool])
genSeq _ _ [] = ([], [], [])
genSeq pc top (n : ns) =
  let (is, ws, fs) = gen pc top n
      (is', ws', fs') = genSeq (pc + length is) top ns
   in (is <> is', ws <> ws', fs <> fs')

gen :: Int -> Bool -> Node -> ([Instr], [Text], [Bool])
gen pc top = \case
  Lit t -> lits (map tokKey (tokenize t))
  Var name original match -> case Re.compile match of
    Right re -> ([IVar name re], [], [False])
    -- an unusable regex can still match the text it stands for
    Left err ->
      let (is, _, fs) = lits (map tokKey (tokenize original))
       in (is, ["var " <> name <> ": " <> T.pack err <> ", matching its original text instead"], fs)
  Choice alts -> choice pc alts
  where
    lits ks = (map ILit ks, [], map (const top) ks)

-- | split to each alternative in turn, every one but the last jumping to the
-- end when it's done
choice :: Int -> [[Node]] -> ([Instr], [Text], [Bool])
choice _ [] = ([], [], [])
choice pc [alt] = genSeq pc False alt
choice pc (alt : alts) =
  let (body, ws, _) = genSeq (pc + 1) False alt
      restPc = pc + 1 + length body + 1
      (rest, ws', _) = choice restPc alts
      end = restPc + length rest
      is = ISplit (pc + 1) restPc : body <> [IJmp end] <> rest
   in (is, ws <> ws', map (const False) is)

data Subject = Subject
  { sText :: Text,
    sChars :: VU.Vector Char,
    sKeys :: V.Vector Text,
    sStarts :: VU.Vector Int,
    sEnds :: VU.Vector Int,
    -- | where each key occurs, ascending
    sPositions :: Map.Map Text (VU.Vector Int),
    sNewlines :: VU.Vector Int
  }

subject :: Text -> Subject
subject raw =
  Subject
    { sText = txt,
      sChars = chars,
      sKeys = V.fromList (map tokKey toks),
      sStarts = VU.fromList (map tokStart toks),
      sEnds = VU.fromList (map tokEnd toks),
      sPositions = VU.fromList . reverse <$> Map.fromListWith (<>) [(tokKey t, [i]) | (i, t) <- zip [0 ..] toks],
      sNewlines = VU.elemIndices '\n' chars
    }
  where
    txt = prepare raw
    toks = tokenize txt
    chars = VU.fromList (T.unpack txt)

subjectKeys :: Subject -> Set Text
subjectKeys = Map.keysSet . sPositions

subjectText :: Subject -> Text
subjectText = sText

subjectSize :: Subject -> Int
subjectSize = V.length . sKeys

-- | the 1-based line a token starts on. one past the last token is the
-- last line
lineOfToken :: Subject -> Int -> Int
lineOfToken s i = 1 + newlinesBefore 0 (VU.length nls)
  where
    nls = sNewlines s
    off
      | i < V.length (sKeys s) = sStarts s VU.! i
      | otherwise = max 0 (VU.length (sChars s) - 1)
    newlinesBefore lo hi
      | lo >= hi = lo
      | nls VU.! mid < off = newlinesBefore (mid + 1) hi
      | otherwise = newlinesBefore lo mid
      where
        mid = (lo + hi) `div` 2

subjectTokens :: Subject -> [Token]
subjectTokens s = zipWith3 Token (V.toList (sKeys s)) (VU.toList (sStarts s)) (VU.toList (sEnds s))

data Mode
  = -- | the whole text is the license (B.3.3: no additional text)
    Exactly
  | -- | the license is somewhere inside the text
    Within
  deriving stock (Eq, Show)

data Result
  = -- | first and one-past-last token of the match
    Matched !Int !Int
  | -- | the furthest token any attempt got to, and the instruction it was
    -- stuck on, for explaining the failure
    NoMatch !Int !Int
  deriving stock (Eq, Show)

run :: Mode -> Matcher -> Subject -> Result
run mode m s
  | not (all (`Map.member` sPositions s) (mRequired m)) = NoMatch 0 0
  | otherwise = case mode of
      Exactly -> fst (search (== n) IS.empty (0, 0) 0 [(0, 0)])
      Within -> case firstStart (const True) IS.empty (0, 0) starts of
        (Matched a b, pc) -> tighten pc a b
        (r, _) -> r
  where
    prog = mProg m
    n = V.length (sKeys s)
    width = n + 1
    keyAt i = sKeys s V.! i
    occurrencesFrom k from = case Map.lookup k (sPositions s) of
      Nothing -> []
      Just ps -> VU.toList (VU.drop (firstAtLeast ps from 0 (VU.length ps)) ps)
    firstAtLeast ps x lo hi
      | lo >= hi = lo
      | ps VU.! mid < x = firstAtLeast ps x (mid + 1) hi
      | otherwise = firstAtLeast ps x lo mid
      where
        mid = (lo + hi) `div` 2
    startOff i = if i < n then sStarts s VU.! i else VU.length (sChars s)
    gapStart i = if i > 0 then sEnds s VU.! (i - 1) else 0

    -- inside a larger text, a match starts at a literal that can come first
    -- (after leaving out leading optionals), or at the first required one.
    -- vars before that, like a copyright line, are left unmatched
    starts =
      sortOn
        fst
        [ (pos, pc)
        | pc <- IS.toList (IS.fromList (maybe id (:) (mAnchor m) (leadingLits 0 IS.empty))),
          ILit k <- [prog V.! pc],
          pos <- occurrencesFrom k 0
        ]
    leadingLits pc seen
      | pc `IS.member` seen = []
      | otherwise = case prog V.! pc of
          ILit _ -> [pc]
          ISplit a b -> leadingLits a seen' <> leadingLits b seen'
          IJmp a -> leadingLits a seen'
          _ -> []
      where
        seen' = IS.insert pc seen

    -- states that failed once fail from any start, as long as what counts
    -- as done stays the same, so the visited set carries over
    firstStart done visited best = \case
      [] -> (uncurry NoMatch best, 0)
      (pos, pc) : rest -> case search done visited best pos [(pc, pos)] of
        (r@Matched {}, _) -> (r, pc)
        (NoMatch bp bpc, visited') -> firstStart done visited' (bp, bpc) rest

    -- the leftmost match can start too early: a header's
    -- Copyright <<var .+>> matches from the first "copyright" anywhere above
    -- it. so try later places for the same first literal inside the match,
    -- last first, for one that ends in the same place. only the same
    -- literal, so a title the match starts with isn't traded for the first
    -- required words after it
    tighten pc a b =
      let later = reverse [st | st@(pos, pc') <- starts, pc' == pc, pos > a, pos < b]
       in case firstStart (== b) IS.empty (0, 0) later of
            (r@Matched {}, _) -> r
            (NoMatch _ _, _) -> Matched a b

    search done visited best@(bestPos, _) origin = \case
      [] -> (uncurry NoMatch best, visited)
      (pc, pos) : stack
        | IS.member key visited -> search done visited best origin stack
        | otherwise -> case prog V.! pc of
            ILit k
              | pos < n && keyAt pos == k -> continue [(pc + 1, pos + 1)]
              | otherwise -> stuck
            IJmp a -> continue [(a, pos)]
            ISplit a b -> continue [(a, pos), (b, pos)]
            IDone
              | done pos -> (Matched origin pos, visited')
              | otherwise -> stuck
            IVar _ re -> case varEnds re pc pos of
              [] -> stuck
              js -> continue [(pc + 1, j) | j <- js]
        where
          key = pc * width + pos
          visited' = IS.insert key visited
          continue next = search done visited' best' origin (next <> stack)
          stuck = search done visited' best' origin stack
          !best' = if pos > bestPos then (pos, pc) else best

    -- the token positions a var starting at pos can end at, nearest first.
    -- the list is lazy: candidates are checked in groups of 1, 2, 4, ...,
    -- each with the regex run only as far as the group's last candidate, so
    -- a .+ var whose match comes early never scans the rest of the text
    varEnds re pc pos =
      let follow = nextReal (pc + 1)
          candidates = case prog V.! follow of
            ILit k -> occurrencesFrom k pos
            _ -> [pos .. n]
          -- a var can start anywhere between the token before it and its
          -- first token, since the gap can hold punctuation that was
          -- dropped, like the // in https://
          inGroups size cs = case splitAt size cs of
            ([], _) -> []
            (group, rest) ->
              let ends = Re.endsUpTo (startOff (last group)) re (sChars s) (gapStart pos) (startOff pos)
               in filter (fits ends) group <> inGroups (size * 2) rest
          -- like Java, which counts the tokens in what the regex matched,
          -- a match can end partway into the var's last token: (\*or\*|or)
          -- covers a token or* whose leading * went with the comment markers
          fits ends j =
            Re.anyEndIn ends (if j > pos then sStarts s VU.! (j - 1) + 1 else gapStart j) (startOff j)
       in inGroups 1 candidates
    nextReal pc = case prog V.! pc of
      IJmp a -> nextReal a
      _ -> pc

-- | what the template expects from a pc on: literal keys and var names,
-- following the first alternative of each choice
expectedAt :: Matcher -> Int -> Int -> [Text]
expectedAt m pc0 count = go pc0 count (IS.empty :: IS.IntSet)
  where
    prog = mProg m
    go pc k seen
      | k <= 0 || pc >= V.length prog || IS.member pc seen = []
      | otherwise =
          let seen' = IS.insert pc seen
           in case prog V.! pc of
                ILit t -> t : go (pc + 1) (k - 1) seen'
                IVar name _ -> ("<" <> name <> ">") : go (pc + 1) (k - 1) seen'
                ISplit a _ -> go a k seen'
                IJmp a -> go a k seen'
                IDone -> ["<end of license>"]
