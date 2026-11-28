-- ANCHOR: pragmas
{-# LANGUAGE QuasiQuotes         #-}
{-# LANGUAGE OverloadedRecordDot #-}
-- ANCHOR_END: pragmas
module Main (main) where

-- ANCHOR: imports
import Control.Exception
  (SomeException, evaluate, fromException, throwIO, try)
import System.Timeout (timeout)
import Data.Either (isLeft)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Text (Text)
import Data.Text qualified as T
import Numeric (showHex)
import Test.Hspec hiding (before)
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck hiding (GaveUp, Negative, Positive, once)
import Text.Regex.Pcre2 qualified as Pcre2


import MiniRegex hiding (engine, source)
import MiniRegex.Engine
  ( nonEmptyAt, nonEmptyWithinBy, scanSwitching, searchCounting
  , searchCountingBy, searchFrom, searchWithin
  , searchFromCont, searchFromList, budgetFor )
import MiniRegex.Linear.Pike (scanPike)
import MiniRegex.Linear.PikeST (scanPikeST)
import MiniRegex.Machine.Compile (compileTree, listing, programSize)
import MiniRegex.Machine.Program (instructions)
import MiniRegex.Machine.Program qualified as Prog
import MiniRegex.Machine.Race (findRacing, findRacingWithin)
import MiniRegex.Tools.Compat
-- ANCHOR: prefilterimport
import MiniRegex.Machine.Prefilter
  ( Lead (..), Prefilter (..), Start (..), innerOf, kmpPlaces, kmpTable
  , literalsOf, textPlaces )
-- ANCHOR_END: prefilterimport
import Data.Text.Unsafe (lengthWord8)
import MiniRegex.Match.Cursor
  (Cursor, at, back, before, byte, cursorAt, rest, stepOver, taken)
import Data.Foldable (toList)
import Data.Maybe (isJust)
import MiniRegex.Examples
import MiniRegex.Pattern.Groups (calls, groupCount)
import MiniRegex.Pattern.Parser
import MiniRegex.Pattern.Pretty
import MiniRegex.Pattern.Syntax
import MiniRegex.Types (Regex (..), program)
import MiniRegex.Backtrack.Bounded
  (boundedFits, canBound, scanBounded, scanBoundedAtTheDoor)
import MiniRegex.Backtrack.STVM (scanVMST, scanVMSTFresh)
import MiniRegex.Unicode (caseVariants, fold)
import MiniRegex.Backtrack.VM (scanVM)
-- ANCHOR: emojiimports
import MiniRegex.Match.Cursor (headOf)
import MiniRegex.Unicode.Grapheme
import MiniRegex.Unicode.Ucd
  ( GraphemeBreak (..), Conjunct (..), bidiClassNamed, binaryNamed
  , conjunct, graphemeBreak, isExtendedPictographic )
import Data.Array.Unboxed qualified as U
import Data.Map.Strict qualified as Map
import Data.Text.IO qualified as TIO
import Numeric (readHex)
-- ANCHOR_END: emojiimports
-- ANCHOR: dfaimports
import MiniRegex.Linear.LazyDFA
  (canDfa, dfaFind, dfaFindAll, dfaFor, othersLimit, reversePattern)
import Data.Maybe (fromMaybe)
-- ANCHOR_END: dfaimports
import RegexAnswers
-- ANCHOR: regexbaseimports
import Data.Array (elems, (!))
import Text.Regex.MiniRegex qualified as RB
-- ANCHOR_END: regexbaseimports
-- ANCHOR: neighborimports
import Neighbor qualified
import NeighborMini qualified
-- ANCHOR_END: neighborimports
-- ANCHOR: portableimports
import MiniRegex.Tools.Portable (countGold, datesIn, firstWord, salesIn)
import Text.Regex.TDFA qualified as TDFA
-- ANCHOR_END: portableimports
-- ANCHOR: polishimports
import Data.Set qualified as Set
import Data.List (intercalate)
import MiniRegex.Tools.Grep
import MiniRegex.Pattern.Groups (alwaysGroups)
import MiniRegex.Tools.Quote qualified as Q
import MiniRegex.Tools.Quoted
import MiniRegex.Tools.Typed qualified as Typed
import Options.Applicative (defaultPrefs, execParserPure, getParseResult)
import PolishAnswers
-- ANCHOR_END: polishimports
-- ANCHOR_END: imports

-- ANCHOR: gens
-- ANCHOR: grouped
-- 🎲 Patterns with groups of every kind, sometimes repeated, sometimes
--    in one branch only: for the groups that are always set.
-- いろいろなグループのあるパターン。ときどきくり返し、ときどき片方の
-- 枝にだけある。必ず使われるグループのため
genGrouped :: Gen Text
genGrouped = T.pack <$> sized (\n -> pattern (min 3 n))
  where
    -- a pattern: one or two branches
    -- パターン：枝が1本か2本
    pattern :: Int -> Gen String
    pattern 0 = elements ["a", "b", "", "ab"]
    pattern d = do
      k  <- frequency [(3, pure 1), (1, pure 2)]
      bs <- vectorOf k (branch d)
      pure (intercalate "|" bs)
    -- a branch: one to three pieces
    -- 枝：部品が1つから3つ
    branch d = do
      m <- chooseInt (1, 3)
      concat <$> vectorOf m (piece d)
    -- a piece: a letter, or a group of some kind, maybe repeated
    -- 部品：文字か、何かのグループ（くり返すこともある）
    piece d = do
      inner <- pattern (d - 1)
      open  <- frequency
        [ (4, pure "("), (2, pure "(?<g>"), (1, pure "(?:"), (1, pure "(?=")
        , (1, pure "(?!"), (1, pure "(?|"), (1, pure "(?>") ]
      q     <- frequency
        [ (6, pure ""), (1, pure "?"), (1, pure "*"), (1, pure "+")
        , (1, pure "{0}"), (1, pure "{1,2}"), (1, pure "??") ]
      atom  <- elements ["a", "b"]
      frequency [(2, pure atom), (3, pure (open ++ inner ++ ")" ++ q))]
-- ANCHOR_END: grouped

-- 🎲 Short texts of a, b and 日 (a character of three bytes in UTF-8,
--    so that counting characters and counting bytes would differ).
-- a・b・日 でできた短い文字列（日は UTF-8 で3バイトなので、文字で
-- 数えるのとバイトで数えるのとで、答えが変わる）
genText :: Gen Text
genText = T.pack <$> listOf (elements "ab日")

-- 🎲 Short texts of a, b and newlines (for ^, $ and .).
-- a・b と改行の短い文字列（^・$・. のため）
genLines :: Gen Text
genLines = T.pack <$> listOf (frequency [(3, elements "ab"), (1, pure '\n')])

-- 🎲 For the chapter on learning from other lands: patterns with a
--    text inside, or of texts only, and characters to make texts of.
-- よその国に学ぶ章のため：内側に文字列のあるパターンと、文字列だけの
-- パターン。文字列を作る文字
lessonPatterns :: [Text]
lessonPatterns =
  [ "\\d{4}-\\d{2}", "\\d{2}-\\d", "[\\w.+-]+@[\\w-]+\\.[\\w.-]+"
  , "(\\w+) sold (\\d+)", "\\w+ s", "a\\w-", "(\\w+)@", "\\w+@\\w"
  , "(?i)\\w+@", "[a@]+@b", "Go|Gold", "Gold|Go", "ab|b|abc", "a|aa"
  , "(?i)ok", "(?i)sold|so", "日|日本", "(\\w+)@\\1", "(\\w+)@(?=\\1)"
  , "\\d\\w+@", "a\\w+@" ]

lessonChars :: [Char]
lessonChars = "12a-@.b s+é日本soldGOgOKkK\x212A"


-- 🎲 Short texts of a and b only.
-- a と b だけの短い文字列
genAscii :: Gen Text
genAscii = T.pack <$> listOf (elements "ab")

-- 🎲 Patterns of a and b, now and then with a sign that has a meaning.
-- a と b のパターン。ときどき、意味を持つ記号がまざる
genPattern :: Gen Text
genPattern = T.pack <$> resize 4 (listOf piece)
  where
    piece = frequency
      [ (8, elements "ab")
      , (2, elements ".*+?|()[]{}^$")
      ]

-- 🔦 The places of the pieces of a plain text (not empty) in a text,
--    found the simple way: try every place from the left, and jump
--    over each piece found.
-- ふつうの文字列（空でない）が出てくる場所を、素朴に求める：左から
-- 1つずつ試し、見つけたら、その分だけ飛ばす
placesOf :: Text -> Text -> [Int]
placesOf needle = go 0
  where
    go place t
      | T.null t                 = []
      | needle `T.isPrefixOf` t  = place : go (place + n) (T.drop n t)
      | otherwise                = go (place + 1) (T.drop 1 t)
    n = T.length needle

-- ANCHOR: lastof
-- 🔚 The last character of a text (Nothing if it is empty): what the
--    cursor at the end has before it.
-- 文字列の最後の文字（空なら Nothing）。終わりのしおりの、すぐ前の文字
lastOf :: Text -> Maybe Char
lastOf t
  | T.null t  = Nothing
  | otherwise = Just (T.last t)
-- ANCHOR_END: lastof

-- 📍 A cursor at the start of a text.
-- 文字列の頭に置いたしおり
cursorAtStart :: Text -> Cursor
cursorAtStart t = maybe (error "no cursor") id (cursorAt t 0)

-- 🚩 Our flags, as the pcre2 library's options. MiniRegex's \d and \w
--    are Unicode: that is PCRE2's Ucp.
-- MiniRegex のフラグを、pcre2 のライブラリのオプションに。MiniRegex の
-- \d・\w は Unicode なので、PCRE2 の Ucp を付ける
pcre2Options :: [Option] -> Pcre2.Option
pcre2Options opts = Pcre2.Ucp <> foldMap one opts
  where
    one Multiline = Pcre2.Multiline
    one DotAll    = Pcre2.DotAll
    one Caseless  = Pcre2.Caseless
    one _         = mempty

-- 🎲 Characters from blocks that Unicode 16 and 17 agree on (the pcre2
--    library has PCRE2 10.47, of Unicode 16; GHC and PCRE2 10.49 are
--    Unicode 17): letters with and without case, digits of many
--    kinds, spaces, signs, kana and kanji.
-- Unicode 16 と 17 で変わっていない区画の文字（pcre2 のライブラリの
-- 中は PCRE2 10.47 で Unicode 16。GHC と PCRE2 10.49 は Unicode 17）：
-- 大文字と小文字のある文字とない文字、いろいろな数字、空白、記号、
-- かなと漢字
genUnicodeChar :: Gen Char
genUnicodeChar = frequency
  [ (3, chooseEnum (' ', '~'))
  , (2, chooseEnum ('\xA0', '\x24F'))     -- Latin-1, Latin Extended
  , (2, chooseEnum ('\x370', '\x4FF'))    -- Greek, Cyrillic
  , (1, chooseEnum ('\x10A0', '\x10FF'))  -- Georgian
  , (1, chooseEnum ('\x13A0', '\x13F5'))  -- Cherokee
  , (1, chooseEnum ('\x1E00', '\x1FFF'))  -- Latin and Greek extended
  -- (but U+20C1, the Saudi riyal sign, is new in Unicode 17)
  -- （ただし U+20C1 のサウジ・リヤルの記号は、Unicode 17 で足された）
  , (1, chooseEnum ('\x2000', '\x215F') `suchThat` (/= '\x20C1'))
  , (1, chooseEnum ('\x3000', '\x30FF'))  -- CJK signs, kana
  , (1, chooseEnum ('\x4E00', '\x4E80'))  -- kanji
  , (1, chooseEnum ('\xFF00', '\xFF5E'))  -- full width
  , (1, elements "\x1D7CE\x1D7CF\x10400\x10428\x212A\x17F\x130\x131")
  ]

-- 🎲 Short texts of letters with other cases, digits, kana and \n.
-- ほかの形のある文字、数字、かな、改行の短い文字列
genUnicodeLines :: Gen Text
genUnicodeLines = T.pack <$> listOf (elements "aAbBkK\x212Asſé É1１日の \n_")

-- 🧺 The classes to try one character on.
-- 1文字ずつ試す、文字の集まり
unicodeClasses :: [Text]
unicodeClasses =
  [ "\\d", "\\w", "\\s", "\\h", "\\v", "\\D", "\\W"
  , "[[:alpha:]]", "[[:alnum:]]", "[[:punct:]]", "[[:graph:]]"
  , "[[:print:]]", "[[:xdigit:]]", "[[:space:]]", "[[:word:]]"
  , "[[:cntrl:]]", "[[:upper:]]", "[[:lower:]]", "[[:blank:]]"
  , "\\p{L}", "\\p{Lu}", "\\p{Lc}", "\\p{N}", "\\p{P}", "\\p{S}"
  , "\\p{Zs}", "\\p{Han}", "\\p{Greek}", "\\p{sc:Latin}"
  , "\\p{Hiragana}", "\\p{Katakana}", "\\p{Common}"
  , "\\p{Xan}", "\\p{Xwd}", "\\p{Xps}", "\\p{Xsp}"
  , "(?i)\\p{Lu}", "(?i)[[:upper:]]", "(?a)\\w", "(?aP)[[:alpha:]]" ]

-- ✍️ One character as a pattern: \x{...}.
-- 1文字をパターンに：\x{...}
charPattern :: Char -> Text
charPattern c = "\\x{" <> T.pack (showHex (fromEnum c) "") <> "}"

-- 🐢 The same, with PCRE2's start optimizations turned off. They can
--    change the answer when a group refers back to itself: (bb|\1*a)
--    finds nothing in "\na" with them, and "a" without them, as
--    MiniRegex does.
-- 同じものに、PCRE2 の「探し始める前の最適化」を切るオプションを足す。
-- グループが自分自身を参照すると、最適化で答えが変わることがある：
-- (bb|\1*a) は "\na" に、最適化ありだと何も見つけず、なしだと
-- MiniRegex と同じく "a" を見つける
pcre2Exact :: [Option] -> Pcre2.Option
pcre2Exact opts = Pcre2.NoStartOptimize <> pcre2Options opts

-- 🧵 a, x, b, y, c ...: one from each, in turn.
-- 交互に1つずつ並べる
weave :: [a] -> [a] -> [a]
weave (a : as) bs = a : weave bs as
weave []       bs = bs

-- 🧪 surely, with flags.
-- フラグつきの surely
surelyWith :: [Option] -> Text -> Regex
surelyWith opts src = either (error . show) id (compileWith opts src)
-- 🧺 The whole match and every group, a group that found nothing as
--    "" (the way the pcre2 library gives them).
-- 一致の全体と全部のグループ。何も見つけなかったグループは ""
-- （pcre2 のライブラリの渡し方）
allGroups :: Match -> NonEmpty Text
allGroups m = matchText m :| map (maybe "" spanText) (matchGroups m)

-- 🎲 A template with the groups 0 to n, $$ and plain characters.
-- 0 から n のグループ、$$、ふつうの文字でできたテンプレート
genTemplate :: Int -> Gen Text
genTemplate n = T.concat <$> resize 5 (listOf (elements parts))
  where
    parts = ["x", "-", "$$", "$0"]
         ++ concat [["$" <> num i, "${" <> num i <> "}"] | i <- [1 .. n]]
    num   = T.pack . show

-- ⏱️ The two answers are the same. But give up after a second, as the
--    meter does: a random tree can be of the doubling kind, like
--    (a+)+b. A pair that PCRE2 gave up on (its match limit) is set
--    aside, too.
-- 2つの答えが同じ。ただし、メーターと同じく、1秒であきらめる。でたらめな
-- 木が、(a+)+b のような倍々の木のこともあるから。PCRE2 があきらめた組
-- （ステップ数の上限）も、脇に置く
agreeWithin :: (Eq a, Show a) => a -> a -> Test.QuickCheck.Property
agreeWithin ours theirs = ioProperty $ do
  answer <- timeout 1000000 (try (evaluate (ours == theirs)))
  case answer of
    Nothing -> pure (label "set aside: slow" True)
    Just (Left e)
      | Just (_ :: Pcre2.SomePcre2Exception) <- fromException e ->
          pure (label "set aside: PCRE2 gave up" True)
      -- the VM's own limit on the steps (GaveUp), from this chapter on
      -- VM 自身のステップ数の上限（GaveUp）。命令の列の章から
      | Just (GaveUp _) <- fromException e ->
          pure (label "set aside: MiniRegex gave up" True)
      | otherwise -> throwIO e
    Just (Right same) ->
      pure (counterexample (show ours ++ " /= " ++ show theirs) same)
-- ANCHOR_END: gens

-- ANCHOR: wild
-- 🎲 Wilder patterns, to look for wrong ones: signs, digits, \ and
--    some letters that mean something after a \ or a (?.
-- 荒っぽいパターン。まちがったパターンを探すため：記号、数字、\ と、
-- \ や (? のうしろで意味を持つ文字
genWild :: Gen Text
genWild = T.pack <$> resize 8 (listOf piece)
  where
    piece = frequency
      [ (6, elements "ab")
      , (4, elements "()[]{}|*+?^$.")
      , (2, elements "\\")
      , (1, elements "0129,-:<>=!#P'")
      , (1, elements "dQExcnyiKbR")
      ]

-- 🚧 What PCRE2 says about a pattern: Nothing when it compiles, or the
--    message of its error.
-- PCRE2 がパターンについて言うこと：コンパイルできれば Nothing、
-- できなければ、そのエラーの文
pcre2Error :: Text -> IO (Maybe Text)
pcre2Error p = do
  result <- try (evaluate (Pcre2.matches p ""))
  pure $ case result of
    Right _ -> Nothing
    Left (e :: SomeException) ->
      let firstLine = T.takeWhile (/= '\n') (T.pack (show e))
      in  Just (T.strip (T.drop 1 (T.dropWhile (/= ':') firstLine)))
-- ANCHOR_END: wild

-- ANCHOR: trees
-- 🌳 Random trees, to write back and read again. Names are left out
--    (two of the same name would be wrong); a test below has them.
-- でたらめな木。書き戻して、読み直すため。名前のグループは入れない
-- （同じ名前が2つあると、まちがいになる）。下のテストで別に確かめる
genTree :: [Greed] -> Int -> Gen Pattern
genTree greeds depth = do
  n <- chooseInt (1, 3)
  bs <- vectorOf n genBranch
  pure (Pattern (NE.fromList bs))
  where
    genBranch = Branch <$> resize 4 (listOf genPiece)
    genPiece = frequency
      [ (1, Anchor <$> elements
              [LineStart, LineEnd, TextStart, TextEnd, LastLineEnd])
      -- \b and \B, and \K
      -- \b と \B、\K
      , (1, Anchor <$> (elements [WordBoundary, NotWordBoundary]
                          <*> elements [AsciiOnly, AllUnicode]))
      , (1, pure KeepOut)
      , (6, Quantified <$> genAtom <*> genQuantifier)
      ]
    genAtom = frequency $
      [ (6, Lit <$> genChar)
      , (1, pure AnyChar)
      , (1, pure Anything)
      , (2, Class <$> genClass)
      -- (?i): only what the parser would wrap
      -- (?i)：パーサーが包むものだけ
      , (2, NoCase . Lit <$> elements "abkKsé")
      , (1, NoCase . Class <$> genClass)
      ] ++
      [ (2, Group <$> elements [Numbered, NonCapturing, BranchReset]
                  <*> genTree greeds (depth - 1))
      | depth > 0 ] ++
      -- atomic groups and looks
      -- アトミックグループと「見る」もの
      [ (1, Atomic <$> genTree greeds (depth - 1))
      | depth > 0 ] ++
      [ (2, Look <$> elements [Ahead, Behind]
                 <*> elements [Positive, Negative]
                 <*> genTree greeds (depth - 1))
      | depth > 0 ] ++
      [ (1, Backref <$> chooseInt (1, 3))
      , (1, NoCase . Backref <$> chooseInt (1, 3)) ]
    -- one reach for a whole class: (?aD) cannot be on and off at once
    -- 集まり1つに、届く範囲は1つ：(?aD) を付けて、同時に外すことはできない
    genClass = do
      neg <- arbitrary
      reach <- elements [AsciiOnly, AllUnicode]
      first <- genItem reach
      others <- resize 3 (listOf (genItem reach))
      pure (CharClass neg (first :| others))
    genItem reach = frequency
      [ (3, Single <$> genChar)
      , (2, do a <- genChar
               b <- genChar
               pure (Range (min a b) (max a b)))
      , (2, Builtin <$> arbitrary <*> genType reach)
      ]
    -- (no [:upper:], [:lower:], \p{Lu}: (?i) turns them into others)
    -- （[:upper:]・[:lower:]・\p{Lu} は入れない。(?i) がほかのものにする）
    genType reach =
      elements
        [ Digit reach, WhiteSpace reach, Word reach, HSpace, VSpace
        , Posix reach "alpha", Posix reach "digit", Posix reach "punct"
        , Property (Category "L"), Property (Category "Nd")
        , Property (Category "Lc"), Property AnyCode ]
    genQuantifier = do
      c <- frequency
        [ (4, pure (Count 1 (Just 0)))
        , (1, Count <$> small <*> oneof [pure Nothing, Just <$> small])
        ]
      Quantifier c <$> elements greeds
    small = fromIntegral <$> chooseInt (0, 3)

-- 🔗 Make every \n in a tree point at a group that is there (or, with
--    no group at all, turn it into the character a).
-- 木の中の \n が、どれも本当にあるグループを指すようにする（グループが
-- 1つもなければ、文字の a にする）
fixRefs :: Pattern -> Pattern
fixRefs tr = goP tr
  where
    count = groupCount tr
    goP (Pattern bs) = Pattern (fmap goB bs)
    goB (Branch ps)  = Branch (map goPiece ps)
    goPiece (Quantified a q) = Quantified (goA a) q
    goPiece other            = other
    goA (Group c p) = Group c (goP p)
    goA (Atomic p)  = Atomic (goP p)
    goA (Look d s p) = Look d s (goP p)
    goA (Backref n)
      | count == 0 = Lit 'a'
      | otherwise  = Backref ((n - 1) `mod` count + 1)
    goA (NoCase (Backref n))
      | count == 0 = Lit 'a'
      | otherwise  = NoCase (Backref ((n - 1) `mod` count + 1))
    goA a = a

-- ANCHOR: fixlooks
-- 👀 Make the looks right: no \K in a look, and a lookbehind with a
--    limit (no *, + or {n,} in it) and no back reference.
-- 「見る」ものを正しくする：中に \K を置かない。後読みには上限を付け
-- （* や + や {n,} を置かない）、後方参照を置かない
fixLooks :: Pattern -> Pattern
fixLooks = goP False False
  where
    goP look behind (Pattern bs) = Pattern (fmap (goB look behind) bs)
    goB look behind (Branch ps) =
      Branch [ goPiece look behind p | p <- ps, not (look && p == KeepOut) ]
    goPiece look behind (Quantified a q) =
      Quantified (goA look behind a) (if behind then limited q else q)
    goPiece _ _ other = other
    goA look behind a = case a of
      Group c p      -> Group c (goP look behind p)
      Atomic p       -> Atomic (goP look behind p)
      Look Behind s p -> Look Behind s (goP True True p)
      Look d s p     -> Look d s (goP True behind p)
      Backref _ | behind -> Lit 'a'
      NoCase (Backref _) | behind -> Lit 'a'
      _              -> a
    limited (Quantifier (Count n Nothing) g) = Quantifier (Count n (Just 2)) g
    limited q = q
-- ANCHOR_END: fixlooks

-- ANCHOR: genlinear
-- 🚂 Random trees the Pike VM can run: an atomic group becomes a plain
--    group, a look or a back reference becomes a character, and a
--    possessive repeat a greedy one.
-- Pike VM で動かせる、でたらめな木：アトミックグループはふつうの
-- グループに、「見る」ものと後方参照は文字に、所有的なくり返しは欲ばりに
genTreeLinear :: Gen Pattern
genTreeLinear = goP <$> genTree [Greedy, Lazy] 2
  where
    goP (Pattern bs) = Pattern (fmap goB bs)
    goB (Branch ps)  = Branch (map goPiece ps)
    goPiece (Quantified a (Quantifier c g)) =
      Quantified (goA a) (Quantifier c (if g == Possessive then Greedy else g))
    goPiece other = other
    goA a = case a of
      Group c p          -> Group c (goP p)
      Atomic p           -> Group NonCapturing (goP p)
      Look {}            -> Lit 'b'
      Backref _          -> Lit 'a'
      NoCase (Backref _) -> Lit 'a'
      _                  -> a
-- ANCHOR_END: genlinear

-- ANCHOR: gentreedfa
-- 🔁 The DFA's answer when it has one, else the VM's: what find and
--    findAll do on a long text, on a text of any length.
-- DFA が答えればそれ、でなければ VM。長い文字列での find・findAll と
-- 同じことを、どんな長さの文字列でも
viaDfa :: Regex -> Text -> [Match]
viaDfa re t = fromMaybe (findAllVM re t) (dfaFindAll re t)

firstViaDfa :: Regex -> Text -> Maybe Match
firstViaDfa re t = fromMaybe (findVM re t) (dfaFind re t 0)

-- 🎲 a and b, n of them, with no pattern that repeats soon (a simple
--    LCG from 618)
-- a と b を n 個、すぐにはくり返さないように（618 から始める簡単な LCG）
abText :: Int -> Text
abText n = T.pack (take n (map ab (drop 1 (iterate next 618))))
  where
    next x = (x * 1103515245 + 12345) `mod` 2147483648 :: Int
    ab x = if x `div` 65536 `mod` 2 == 0 then 'a' else 'b'

-- 🎲 For the chapter on the lazy DFA: the same, without anchors and \K
--    (the DFA does not run them), so that more patterns go by the DFA.
-- lazy DFA の章のため：同じ木から、アンカーと \K を抜いたもの（DFA は
-- 動かさないので）。DFA を通るパターンが増える
genTreeDfa :: Gen Pattern
genTreeDfa = goP <$> genTreeLinear
  where
    goP (Pattern bs) = Pattern (fmap goB bs)
    goB (Branch ps)  = Branch [goPiece p | p <- ps, keep p]
    keep (Anchor _) = False
    keep KeepOut    = False
    keep _          = True
    goPiece (Quantified a q) = Quantified (goA a) q
    goPiece other            = other
    goA (Group c p) = Group c (goP p)
    goA a           = a

-- 🌳 Random trees whose references and looks are all right.
-- 参照と「見る」ものが、どれも正しい、でたらめな木
genTreeRefs :: [Greed] -> Int -> Gen Pattern
genTreeRefs greeds depth = fixLooks . fixRefs <$> genTree greeds depth

-- ANCHOR: gencalls
-- 📞 Random trees with calls: now and then, a character becomes a call
--    of a group that is there (or of the whole pattern). No call in a
--    lookbehind (MiniRegex says "not yet" to that).
-- 呼び出しのある、でたらめな木：ときどき、文字を、あるグループ（か
-- パターン全体）の呼び出しにする。後読みの中には置かない（MiniRegex は
-- 「まだ」と言う）
genTreeCalls :: Gen Pattern
genTreeCalls = withCalls (genTreeRefs [Greedy, Lazy, Possessive] 2)

withCalls :: Gen Pattern -> Gen Pattern
withCalls trees = do
  tr <- trees
  let count = groupCount tr
      goP behind (Pattern bs) = Pattern <$> traverse (goB behind) bs
      goB behind (Branch ps) = Branch <$> traverse (goPiece behind) ps
      goPiece behind (Quantified a q) = (`Quantified` q) <$> goA behind a
      goPiece _ other = pure other
      goA behind a = case a of
        Group c p       -> Group c <$> goP behind p
        Atomic p        -> Atomic <$> goP behind p
        Look Behind s p -> Look Behind s <$> goP True p
        Look d s p      -> Look d s <$> goP behind p
        Lit _ | not behind -> frequency
          [ (5, pure a), (1, Call <$> chooseInt (0, count)) ]
        _               -> pure a
  goP False tr

-- ❓ Does the tree call a group somewhere?
-- 木のどこかで、グループを呼んでいるか
hasCalls :: Pattern -> Bool
hasCalls = not . null . calls
-- ANCHOR_END: gencalls

-- 🌳 The same, without a group repeated {0}: PCRE2 calls (a|^){0}
--    "anchored" and looks only at the start (pcre2test's info says
--    so), which MiniRegex does not copy.
-- 同じもの。ただし {0} でくり返すグループはなし。PCRE2 は (a|^){0} を
-- 「頭に固定」とみなして、頭しか見ない（pcre2test の info で見える）。
-- MiniRegex は、それをまねしない
genTreeForPcre2 :: Gen Pattern
genTreeForPcre2 =
  genTreeRefs [Greedy, Lazy, Possessive] 2 `suchThat` noZeroGroup
  where
    noZeroGroup (Pattern bs) = all branchOk bs
    branchOk (Branch ps) = all pieceOk ps
    pieceOk (Quantified (Group _ p) q) =
      count q /= Count 0 (Just 0) && noZeroGroup p
    pieceOk _ = True

-- 🐛 A range that reaches U+3000 or further, with (?i) somewhere: the
--    pcre2 library's PCRE2 10.47 gets those wrong.
-- U+3000 より先まで届く範囲と、どこかの (?i)：pcre2 のライブラリの中の
-- PCRE2 10.47 は、これをまちがえる
wideRangeNoCase :: [Option] -> Pattern -> Bool
wideRangeNoCase opts tr =
  any wide (rangesOf tr) && (Caseless `elem` opts || hasNoCase tr)
  where
    wide (_, hi) = hi >= '\x3000'
    rangesOf (Pattern bs) = concatMap branchRanges (NE.toList bs)
    branchRanges (Branch ps) = concatMap pieceRanges ps
    pieceRanges (Quantified a _) = atomRanges a
    pieceRanges _                = []
    atomRanges (Class c)    = [(a, b) | Range a b <- NE.toList (items c)]
    atomRanges (NoCase a)   = atomRanges a
    atomRanges (Group _ p)  = rangesOf p
    atomRanges (Atomic p)   = rangesOf p
    atomRanges (Look _ _ p) = rangesOf p
    atomRanges _            = []
    hasNoCase (Pattern bs) = any (\(Branch ps) -> any pieceNoCase ps) bs
    pieceNoCase (Quantified a _) = atomNoCase a
    pieceNoCase _                = False
    atomNoCase (NoCase _)  = True
    atomNoCase (Group _ p) = hasNoCase p
    atomNoCase (Atomic p)   = hasNoCase p
    atomNoCase (Look _ _ p) = hasNoCase p
    atomNoCase _           = False

-- 🎲 The characters of the trees: plain ones, and every sign.
-- 木の文字：ふつうの文字と、記号の全部
genChar :: Gen Char
genChar = elements "ab日 .*+?|()[]{}^$\\-,]0#:"
-- ANCHOR_END: trees

-- ANCHOR: emojihelpers
-- ANCHOR: ranges
-- 🏷️ The ranges the real PCRE2 gave, by name ("emoji 23 23" is #).
-- 本物の PCRE2 の答えの範囲を、名前ごとに（"emoji 23 23" は #）
realRanges :: String -> Map.Map String [(Int, Int)]
realRanges out = Map.fromListWith (flip (++))
  [ (n, [(hexOf a, hexOf b)]) | l <- lines out, [n, a, b] <- [words l] ]
  where
    hexOf s = case readHex s of
      [(x, "")] -> x
      _         -> error s

-- 🏷️ MiniRegex's ranges for a name, without the surrogates (they
--    cannot be in UTF-8, so PCRE2 did not try them).
-- MiniRegex の範囲を名前で。サロゲートは抜く（UTF-8 に書けないので、
-- PCRE2 は試さなかった）
oursOf :: String -> [(Int, Int)]
oursOf name = concatMap noSurrogates (pairs (U.elems table))
  where
    table = case name of
      'b' : 'c' : ':' : short -> snd (surelyJust (bidiClassNamed short))
      _                       -> snd (surelyJust (binaryNamed name))
    surelyJust = fromMaybe (error ("no table: " ++ name))
    pairs (a : b : more) = (a, b) : pairs more
    pairs _              = []
    noSurrogates (a, b)
      | b < 0xD800 || a > 0xDFFF = [(a, b)]
      | otherwise = [ r | r@(x, y) <- [(a, 0xD7FF), (0xE000, b)], x <= y ]
-- ANCHOR_END: ranges

-- ANCHOR: breaktests
-- 🧪 GraphemeBreakTest.txt: each line's text, and its clusters
--    ("÷ 0061 × 0308 ÷" is one cluster, a and the umlaut).
-- GraphemeBreakTest.txt：行ごとの文字列と、そのクラスター
-- （"÷ 0061 × 0308 ÷" はクラスター1つ。a とウムラウト）
breakTests :: String -> [(String, [String])]
breakTests file =
  [ (concat parts, parts)
  | l <- lines file, take 1 l == "÷"
  , let parts = cut (words (takeWhile (/= '#') l)) [] [] ]
  where
    cut [] _ done = reverse done
    cut ("÷" : more) now done
      | null now  = cut more [] done
      | otherwise = cut more [] (reverse now : done)
    cut ("×" : more) now done = cut more now done
    cut (h : more) now done = case readHex h of
      [(x, "")] -> cut more (toEnum x : now) done
      _         -> error h

-- ✂️ Cut with some rules, from the start.
-- 規則を渡して、頭から切る
cutBy :: (Seen -> Char -> Bool) -> String -> [String]
cutBy rules s = go (headOf (T.pack s))
  where
    go k = case clusterEndBy rules k of
      Nothing -> []
      Just k' -> T.unpack (taken k k') : go k'

-- 📍 From every place of the line, where the cluster ends ("1 2 4 4"),
--    the way pcre2/tables.c tells it.
-- 行のどの場所から始めても、クラスターがどこで終わるか（"1 2 4 4"）。
-- pcre2/tables.c と同じ書き方で
endsBy :: (Seen -> Char -> Bool) -> Text -> String
endsBy rules t = unwords
  [ show (maybe 0 at (clusterEndBy rules c))
  | i <- [0 .. T.length t - 1], Just c <- [cursorAt t i] ]
-- ANCHOR_END: breaktests

-- 👨‍👩‍👧 A family: a man, a woman and a girl, with ZWJs between (GHC
--    does not take a ZWJ itself in a string: write it \x200D).
-- 家族：男の人、女の人、女の子のあいだに ZWJ（GHC は文字列の中の ZWJ
-- そのものを読まないので、\x200D と書く）
family :: Text
family = "\x1F468\x200D\x1F469\x200D\x1F467"

-- ANCHOR: pcre2breaks
-- 🐪 The rules of the real PCRE2 10.49: Unicode's, but (1) no GB9c,
--    (2) a regional indicator is cut from an Extend, a ZWJ or a
--    SpacingMark after it, and (3) a Prepend from an emoji after it.
-- 本物の PCRE2 10.49 の規則：Unicode のものから、(1) GB9c がない、
-- (2) 地域指示子のあとの Extend・ZWJ・SpacingMark を切り離す、(3) Prepend の
-- あとの絵文字を切り離す
pcre2Breaks :: Seen -> Char -> Bool
pcre2Breaks seen c
  | p == RegionalIndicator, n `elem` [Extend, ZWJ, SpacingMark] = True
  | p == Prepend, isExtendedPictographic c                       = True
  | conjunctRun seen == ConsLinker, conjunct c == Consonant      = True
  | otherwise = breaksBefore seen c
  where
    p = lastBreak seen
    n = graphemeBreak c
-- ANCHOR_END: pcre2breaks

-- 🎲 Random trees with \X: some # become \X (not in a lookbehind,
--    where \X cannot be).
-- \X のある、でたらめな木：# のいくつかを \X に（後読みの中は別。
-- \X は書けない）
genTreeClusters :: Gen Pattern
genTreeClusters = goP False <$> genTreeRefs [Greedy, Lazy, Possessive] 2
  where
    goP behind (Pattern bs) = Pattern (fmap (goB behind) bs)
    goB behind (Branch ps) = Branch (map (goPiece behind) ps)
    goPiece behind (Quantified a q) = Quantified (goA behind a) q
    goPiece _ other = other
    goA behind a = case a of
      Lit '#' | not behind -> Cluster
      Group c p            -> Group c (goP behind p)
      Atomic p             -> Atomic (goP behind p)
      Look Behind s p      -> Look Behind s (goP True p)
      Look d s p           -> Look d s (goP behind p)
      _                    -> a

-- 🎲 Short texts of what \X looks at: flags, families, skin tones,
--    marks, Hangul, Devanagari, and a, b, # and \n.
-- \X が見るものの短い文字列：国旗、家族、肌の色、結合文字、ハングル、
-- デーヴァナーガリー、a・b・#・\n
genEmojiLines :: Gen Text
genEmojiLines = T.pack <$> listOf (elements
  "ab#\n\r\x301\x200D\xFE0F\x1F1EF\x1F1F5\x1F468\x1F469\x1F467\x1F44D\
  \\x1F3FD\x1100\x1161\xAC00\x915\x94D\x924\x600")
-- ANCHOR_END: emojihelpers

main :: IO ()
main = hspec $ do
  -- ANCHOR: syntax
  describe "the tree / パターンの木" $ do
    -- {2,5} is at least 2, then up to 3 more
    -- {2,5} は「少なくとも2回、そこから、あと3回まで」
    it "{2,5} is 2 and up to 3 more" $
      between 2 5 `shouldBe` Just (Quantifier (Count 2 (Just 3)) Greedy)
    -- {5,2} cannot be made
    -- {5,2} は作れない
    it "{5,2} cannot be made" $
      between 5 2 `shouldBe` Nothing
    -- a plain text is one branch of single characters
    -- ふつうの文字列は、1文字ずつの部品を並べた1本の枝
    it "a plain text is one branch" $
      literal "ab" `shouldBe` Pattern (Branch
        [Quantified (Lit 'a') once, Quantified (Lit 'b') once] :| [])
  -- ANCHOR_END: syntax

  -- ANCHOR: compile
  describe "compile / パターンを作る" $ do
    -- a plain pattern can be compiled
    -- ふつうの文字のパターンは作れる
    it "takes plain characters" $
      fmap source (compile "dragon") `shouldBe` Right "dragon"
    -- \ before a sign is the sign itself
    -- 記号の前の \ は、その記号そのもの
    it "takes \\ before a sign" $
      fmap matchText (find (surely "1\\+1") "1+1=2") `shouldBe` Just "1+1"
    -- the matcher runs *, the flag i, and a*+ too: nothing waits
    -- マッチャーは * も、フラグ i も、a*+ も動かせる。待つものはない
    it "stops nothing at the door" $ do
      fmap source (compile "ab*c") `shouldBe` Right "ab*c"
      fmap source (compile "a(?:b*+)c") `shouldBe` Right "a(?:b*+)c"
      fmap source (compileWith [Caseless] "a") `shouldBe` Right "a"
      fmap source (compileWith [Multiline, DotAll] "^a.")
        `shouldBe` Right "^a."
    -- a \ at the end is wrong, at the same place as PCRE2
    -- 最後の \ はまちがい。場所は PCRE2 と同じ
    it "refuses a \\ at the end, like PCRE2" $
      fmap source (compile "ab\\")
        `shouldBe` Left (Invalid 3 "\\ at end of pattern")
  -- ANCHOR_END: compile

  -- ANCHOR: face
  describe "the face / 使いやすい顔" $ do
    -- the examples of the chapter
    -- 章の例
    it "counts, renames and splits" $ do
      countDragons records `shouldBe` Right 2
      fmap (T.isInfixOf "wyvern scale") (renameDragons records)
        `shouldBe` Right True
      splitLoot "herb, sword, shield"
        `shouldBe` Right ["herb", "sword", "shield"]
    -- the date pattern works now (and finds the room number, too)
    -- 日付のパターンが動く（部屋の番号も見つけてしまう）
    -- (and since the chapter on looking around, not the room number)
    -- （まわりを見る章から、部屋の番号は拾わない）
    it "finds dates (and not the room number)" $
      findDates records `shouldBe`
        Right ["2026-11-19", "2026-11-20", "2026-11-21"]
    -- by hand, a room number looks like a date, too
    -- 手で探すと、部屋の番号も日付に見えてしまう
    it "finds dates by hand (and a room number)" $
      datesByHand records `shouldBe`
        ["2026-11-19", "2026-11-20", "2026-11-21", "1234-56-78"]
    -- an empty pattern is found between all the characters
    -- 空のパターンは、すべての文字のあいだに見つかる
    it "finds an empty pattern everywhere" $ do
      map matchStart (findAll (surely "") "日本") `shouldBe` [0, 1, 2]
      split (surely "") "abc" `shouldBe` ["", "a", "b", "c", ""]
    -- ANCHOR: matchfields
    -- find gives the first one, not any one
    -- find が返すのは、どれかではなく、最初の1つ
    it "finds the first one" $
      fmap (\m -> (matchText m, matchStart m, matchEnd m))
        (find (surely "a") "banana")
        `shouldBe` Just ("a", 1, 2)
    -- isMatch says yes and no
    -- isMatch は「ある」も「ない」も言う
    it "tells if it is there" $ do
      isMatch (surely "nan") "banana" `shouldBe` True
      isMatch (surely "nab") "banana" `shouldBe` False
    -- places are counted in characters
    -- 場所は文字で数える
    it "counts places in characters" $
      fmap (\m -> (matchText m, matchStart m, matchEnd m))
        (find (surely "b") "日本b") `shouldBe` Just ("b", 2, 3)
    -- ANCHOR_END: matchfields
    -- findAll finds the same places as the simple way
    -- findAll は、素朴なやり方と同じ場所を見つける
    prop "findAll agrees with the simple way" $
      forAll genText $ \t -> forAll (genText `suchThat` (not . T.null)) $
        \needle ->
          map matchStart (findAll (surely needle) t)
            === placesOf needle t
    -- split and replaceAll agree with Data.Text
    -- split と replaceAll は、Data.Text と同じ答え
    prop "split and replaceAll agree with Data.Text" $
      forAll genText $ \t -> forAll (genText `suchThat` (not . T.null)) $
        \needle ->
          split (surely needle) t === T.splitOn needle t
            .&&. replaceAll (surely needle) "<>" t
                   === T.replace needle "<>" t
    -- replace changes only the first one
    -- replace は最初の1つだけ
    it "replace changes only the first one" $
      replace (surely "a") "A" "banana" `shouldBe` "bAnana"
    -- replaceWith gets each match
    -- replaceWith には、見つけたものが1つずつ渡る
    it "replaceWith gets each match" $
      replaceWith (surely "an") (T.toUpper . matchText) "banana"
        `shouldBe` "bANANa"
  -- ANCHOR_END: face

  -- ANCHOR: meter
  describe "the compatibility meter / 互換度メーター" $ do
    -- a pattern, its subjects and their answers are read
    -- パターン、入力、答えを読む
    it "reads a group of pcre2test's output" $
      readTests (T.unlines
        [ "/the quick/i"
        , "    the quick fox"
        , " 0: the quick"
        , "\\= Expect no match"
        , "    THE SLOW FOX"
        , "No match"
        , ""
        , "/a"
        , "b/"
        , "\ta\\nb"
        , " 0: a\\x0ab"
        ])
        `shouldBe`
          [ TestCase 2 "the quick" "i" "the quick fox" [" 0: the quick"]
          , TestCase 5 "the quick" "i" "THE SLOW FOX" ["No match"]
          , TestCase 10 "a\nb" "" "a\\nb" [" 0: a\\x0ab"]
          ]
    -- \ escapes of a subject are read like pcre2test
    -- 入力の \ は、pcre2test と同じように読む
    it "decodes a subject" $ do
      decodeSubject "a\\tb\\x41\\x{263a}\\101\\0" `shouldBe`
        Just "a\tbA\x263a\&A\0"
      decodeSubject "\\o{11064}\\N{U+1234}" `shouldBe` Just "\x1234\x1234"
      decodeSubject "abc\\=notbol" `shouldBe` Nothing
      -- what MiniRegex cannot read yet is not read as something else
      -- まだ読めない書き方を、別の文字列と読まない
      decodeSubject "\\[a]{2}" `shouldBe` Nothing
      decodeSubject "\\d" `shouldBe` Nothing
      decodeSubject "a\\" `shouldBe` Just "a"
      decodeSubject "\\" `shouldBe` Just ""
      decodeSubject "\\o{101}\\$" `shouldBe` Just "A$"
    -- a line of only spaces ends a group (it is not a subject)
    -- 空白だけの行で、ひとまとまりが終わる（入力ではない）
    it "ends a group at a line of spaces" $
      readTests (T.unlines
        [ "/X{}/"
        , "    ZZX{}YZ"
        , " 0: X{}"
        , "    "
        , "/X{1234/"
        , "    ZZX{123456"
        , " 0: X{1234"
        ])
        `shouldBe`
          [ TestCase 2 "X{}" "" "ZZX{}YZ" [" 0: X{}"]
          , TestCase 6 "X{1234" "" "ZZX{123456" [" 0: X{1234"]
          ]
    -- answers are written like pcre2test, with the groups
    -- 答えは、pcre2test と同じ形で、グループの行も書く
    it "shows an answer like pcre2test" $ do
      let plain = Modifiers [] False False False False
          withAfter = Modifiers [] False True False False
          utf = Modifiers [] False False True False
      showFound plain "" (findAll (surely "a\tb\xe9") "a\tb\xe9")
        `shouldBe` [" 0: a\\x09b\\xe9"]
      showFound plain "" (findAll (surely "(a)(x)?(c)?") "ab")
        `shouldBe` [" 0: a", " 1: a"]
      showFound plain "" (findAll (surely "(a)(x)?(b)") "ab")
        `shouldBe` [" 0: ab", " 1: a", " 2: <unset>", " 3: b"]
      showFound withAfter "xaybz" (findAll (surely "(a)") "xaybz")
        `shouldBe` [" 0: a", " 0+ ybz", " 1: a"]
      showFound plain "" [] `shouldBe` ["No match"]
      -- with utf, as \x{...}
      -- utf なら \x{...} で
      showFound utf "" (findAll (surely "\\w+") "日\x7fé")
        `shouldBe` [" 0: \\x{65e5}", " 0: \\x{e9}"]
    -- utf, ucp and xx are known now; without ucp, the flag Ascii
    -- utf・ucp・xx も、わかるようになった。ucp がなければ、フラグ Ascii
    it "reads the modifiers" $ do
      flagsOf "g,aftertext,im"
        `shouldBe` Right (Modifiers [Caseless, Multiline, Ascii]
                                    True True False False)
      flagsOf "utf,ucp" `shouldBe` Right (Modifiers [] False False True False)
      flagsOf "xx" `shouldBe` Right (Modifiers [Ascii] False False False True)
      flagsOf "mark" `shouldBe` Left "mark"
    -- the whole of testoutput1: no wrong answers, and the parser
    -- calls no right pattern wrong
    -- testoutput1 の全部：ちがう答えは1つもなく、パーサーは正しい
    -- パターンを「まちがい」と言わない
    it "reads the patterns of 1938 tests, passes 1934, and fails none" $ do
      tests <- readTestFile Latin1 "testdata/testoutput1"
      tally (map readable tests) `shouldBe` Tally 1938 0 710
      let verdicts = map judge tests
      tally verdicts `shouldBe` Tally 1934 0 714
    -- the second book, with UTF: no wrong answers either
    -- 2冊目（UTF あり）も、ちがう答えは1つもない
    it "passes 1364 tests of testoutput4, and fails none" $ do
      tests <- readTestFile Utf8 "testdata/testoutput4"
      tally (map readable tests) `shouldBe` Tally 1364 0 169
      let verdicts = map judge tests
      tally verdicts `shouldBe` Tally 1364 0 169
    -- every line counts now: the groups', too
    -- いまは全部の行をくらべる。グループの行も
    it "compares the groups' lines too" $ do
      judge (TestCase 1 "(a)b" "" "ab" [" 0: ab", " 1: a"]) `shouldBe` Pass
      judge (TestCase 1 "(a)b" "" "ab" [" 0: ab", " 1: b"]) `shouldBe` Fail
      judge (TestCase 1 "a*" "g" "ab" [" 0: a", " 0: ", " 0: "])
        `shouldBe` Pass
    -- a plain i in the pattern is not the flag i (only (?i) is)
    -- パターンの中の、ただの文字の i は、フラグの i ではない（(?i) だけ）
    it "takes only (?i) as caseless, not a letter i" $ do
      judge (TestCase 1 "i" "" "\\xe9i" [" 0: i"]) `shouldBe` Pass
      judge (TestCase 1 "i" "" "\\xe9i" ["No match"]) `shouldBe` Fail
      judge (TestCase 1 "(?i)e" "" "\\xe9" ["No match"])
        `shouldBe` NotYet "caseless without UTF"
  -- ANCHOR_END: meter

  -- ANCHOR: matcher
  describe "the matcher / マッチャー" $ do
    -- each answer was checked with pcre2test 10.49
    -- 答えは、どれも pcre2test 10.49 で確かめた
    -- both matchers: the continuations (find) and the list
    -- 2つのマッチャーの両方：継続（find）と、候補のリスト
    -- the engine compile chose, the backtracking VM too (for a pattern
    -- the Pike VM runs, the backtracking VM would not be tried at all),
    -- and the list of candidates
    -- compile が選んだエンジン、バックトラックの VM も（Pike VM が動かす
    -- パターンだと、バックトラックの VM は一度も試されないから）、候補の
    -- リスト
    let finds opts p t answer = it (show (opts, p, t)) $ do
          let re = surelyWith opts p
          fmap matchText (find re t) `shouldBe` answer
          fmap matchText (find (backtracking (everywhere re)) t)
            `shouldBe` answer
          fmap matchText (searchFromList re t 0) `shouldBe` answer
    -- the left branch first
    -- 左の枝が先
    finds [] "a|ab"      "abc"   (Just "a")
    finds [] "ab|a"      "abc"   (Just "ab")
    -- greedy and lazy
    -- 欲ばりと控えめ
    finds [] "a*"        "aaab"  (Just "aaa")
    finds [] "a*"        "baaa"  (Just "")
    finds [] "a*?"       "aaab"  (Just "")
    finds [] "a*?b"      "aaab"  (Just "aaab")
    finds [] "a{2,3}"    "aaaa"  (Just "aaa")
    finds [] "a{2,3}?"   "aaaa"  (Just "aa")
    -- repeats that can take nothing
    -- 何も食べずに回れるくり返し
    finds [] "(a*)*"     "b"     (Just "")
    finds [] "(a*)*"     "aab"   (Just "aa")
    finds [] "(?:a*)*b"  "aaac"  Nothing
    finds [] "(?:|a)*"   "aaa"   (Just "")
    finds [] "(?:|a)*x"  "aax"   (Just "aax")
    -- anchors, and the flags m and s
    -- アンカーと、フラグ m・s
    finds [] "^abc$"     "abc\n" (Just "abc")
    finds [] "a$"        "a\n\n" Nothing
    finds [] "^b"        "a\nb"  Nothing
    finds [Multiline] "^b" "a\nb" (Just "b")
    finds [] "a.c"       "a\nc"  Nothing
    finds [DotAll] "a.c" "a\nc"  (Just "a\nc")
    -- after \1, ^ looks at the character the reference took
    -- \1 のあとの ^ は、参照が食べた文字を見る
    finds [Multiline] "(a)\n\\1^b" "a\nab" Nothing
    it "finds ^ and $ at each line with m" $ do
      map matchStart (findAll (surelyWith [Multiline] "^") "a\nb\n")
        `shouldBe` [0, 2]
      map matchStart (findAll (surelyWith [Multiline] "$") "a\nb\n")
        `shouldBe` [1, 3, 4]
      -- the next search starts just after a newline: ^ looks back at it
      -- 次の探しものが改行のすぐうしろから始まる。^ は、その改行を見る
      map matchText (findAll (surelyWith [Multiline] "a\n|^b") "a\nb")
        `shouldBe` ["a\n", "b"]
    -- (a+)+ lists 2^n - 1 places on n a's
    -- (a+)+ は、a が n 個なら 2^n - 1 個の場所を並べる
    it "lists 2^n - 1 ends for (a+)+" $
      [endsAtStart "(a+)+" (T.replicate n "a" <> "c") | n <- [1 .. 10]]
        `shouldBe` [2 ^ n - 1 | n <- [1 .. 10 :: Int]]
    -- the list of candidates and the continuations agree, groups and
    -- references too
    -- 候補のリストと継続は、同じ答え。グループと後方参照も
    prop "the list and the continuations agree" $
      -- (short texts: a backtracking matcher can take very long on
      --  a long text that does not match)
      -- （短い文字列で。バックトラックのマッチャーは、合わない長い
      --   文字列に、とても長くかかることがある）
      forAll (genTreeRefs [Greedy, Lazy, Possessive] 2) $ \tr ->
        forAll (resize 12 genLines) $ \t ->
        forAll (sublistOf [Multiline, DotAll]) $ \opts ->
          case compileWith opts (render tr) of
            Left e   -> counterexample (show e) False
            Right re ->
              agreeWithin (searchFromList re t 0) (searchFromCont re t 0)
  -- ANCHOR_END: matcher

  -- ANCHOR: vm
  describe "the VM / 仮想機械" $ do
    -- the program the chapter shows
    -- 章が見せるプログラム
    it "compiles colou?r|gr(a|e)y" $
      listing (program (surely "colou?r|gr(a|e)y")) `shouldBe` T.unlines
        [ "  0  split 1, 9", "  1  take c", "  2  take o", "  3  take l"
        , "  4  take o", "  5  split 6, 7", "  6  take u", "  7  take r"
        , "  8  jmp 18", "  9  take g", " 10  take r", " 11  open 1"
        , " 12  split 13, 15", " 13  take a", " 14  jmp 16", " 15  take e"
        , " 16  close 1", " 17  take y", " 18  match" ]
    -- ANCHOR: threeway
    -- the list, the continuations and the VM: the same answer, groups
    -- and \K too, with the flags m, s and i
    -- 候補のリスト、継続、VM：同じ答え。グループと \K も、フラグ m・s・i も
    prop "the three matchers agree" $
      forAll (genTreeRefs [Greedy, Lazy, Possessive] 2) $ \tr ->
        forAll (resize 12 genLines) $ \t ->
        forAll (sublistOf [Multiline, DotAll, Caseless]) $ \opts ->
          case compileWith opts (render tr) of
            Left e   -> counterexample (show e) False
            Right re ->
              let vm = find re t
              in  agreeWithin (vm, vm)
                    (searchFromCont re t 0, searchFromList re t 0)
    -- ANCHOR_END: threeway
    -- ANCHOR: limits
    let field n = T.unwords (take n (cycle names5)) <> "!"
        names5 = ["Mira", "Ruby", "Lam", "GHC", "Perl"]
        names = backtracking (surely "^(\\w+\\s?)+$")
    -- PCRE2 10.49 says "match limit exceeded" to the same, with 8 names
    -- PCRE2 10.49 も、名前が8つで「match limit exceeded」と言う
    it "gives up on ^(\\w+\\s?)+$ and 8 names" $ do
      findWithin defaultLimit names (field 8)
        `shouldBe` Left (GaveUp defaultLimit)
      evaluate (find names (field 8)) `shouldThrow` (== GaveUp defaultLimit)
      evaluate (length (findAll names (field 8)))
        `shouldThrow` (== GaveUp defaultLimit)
    it "answers when there are few names, or no !" $ do
      findWithin defaultLimit names (field 4) `shouldBe` Right Nothing
      fmap (fmap matchEnd) (findWithin defaultLimit names (T.init (field 30)))
        `shouldBe` Right (Just 137)
    it "gives up on (a+)+b, but not on (?>a+)+b" $ do
      let as = T.replicate 30 "a" <> "c"
      isLeft (findWithin 100000
                (backtracking (everywhere (surely "(a+)+b"))) as)
        `shouldBe` True
      findWithin 100000 (surely "(?>a+)+b") as `shouldBe` Right Nothing
      findAllWithin 100000 (backtracking (everywhere (surely "(a+)+b"))) as
        `shouldBe` Left (GaveUp 100000)
    -- one more a, twice the steps
    -- a が1つ増えると、ステップ数は2倍
    it "takes twice the steps for one more a" $
      [ stepsWith Backtracking "(a+)+b" (T.replicate n "a" <> "c")
      | n <- [10 .. 13] ]
        `shouldBe` [14276, 28607, 57274, 114613]
    -- the steps used are never more than the limit, and with enough of
    -- them, the answer is find's
    -- 使ったステップ数は上限以下。ステップ数が足りれば、答えは find と同じ
    prop "keeps to the limit" $
      forAll (genTreeRefs [Greedy, Lazy, Possessive] 2) $ \tr ->
        forAll (resize 12 genLines) $ \t ->
        forAll (chooseInt (0, 300)) $ \limit ->
          let re = surely (render tr)
          in  case searchCounting limit re t 0 of
                (Left gaveUp, used) ->
                  label "gave up" $
                    gaveUp === GaveUp limit .&&. used === limit
                (Right m, used) ->
                  label "answered" $
                    m === find re t .&&. property (used <= limit)
    -- ANCHOR_END: limits
    -- a program too big to make is "not yet", before it is made (PCRE2
    -- says error 120 to this one); a big one that fits is made
    -- 作るには大きすぎるプログラムは、作る前に「まだ」（これには PCRE2 も
    -- エラー 120）。収まる大きなものは作る
    it "says not yet to a program too big to make" $ do
      fmap source (compile "(?:a{65535}){65535}")
        `shouldBe` Left (Unsupported 0 "pattern too large for the VM")
      fmap (`isMatch` "b") (compile "(?:a{100}){1000}") `shouldBe` Right False
    -- the count before making is never less than the real one
    -- 作る前の見積もりは、本物より少なくならない
    prop "counts no fewer instructions than the program has" $
      -- calls too: each called group's body is written once more
      -- 呼び出しも：呼ばれるグループの中身は、もう1度書かれる
      forAll (oneof [genTreeRefs [Greedy, Lazy, Possessive] 2, genTreeCalls])
        $ \tr ->
        programSize tr
          >= fromIntegral (length (instructions (compileTree tr)))
    -- the bodies of called groups are written once more, after Match
    -- 呼ばれるグループの中身は、Match のうしろに、もう1度書かれる
    it "counts the bodies of called groups" $ do
      tr <- either (fail . show) pure
              (parsePattern [] "(((((a{100})))))(?1)(?2)(?3)(?4)(?5)")
      programSize tr
        >= fromIntegral (length (instructions (compileTree tr)))
        `shouldBe` True
    -- a*+ is fenced: the count has room for the fences, too
    -- a*+ は区切りの中：見積もりは、区切りの命令も数える
    it "counts the fences of possessive repeats" $ do
      tr <- either (fail . show) pure
              (parsePattern [] "a*+b*+c*+")
      programSize tr
        >= fromIntegral (length (instructions (compileTree tr)))
        `shouldBe` True
    -- the limit is kept to the step: on the backtracking VM, abc takes
    -- 4 steps (3 takes and the match), so 3 is not enough and 4 is (the
    -- Pike VM, which findWithin chooses for abc, counts its own steps)
    -- 上限は1ステップまで守る：バックトラックの VM では、abc は4ステップ
    -- （take 3つと match）なので、3 では足りず、4 なら足りる（findWithin が
    -- abc に選ぶ Pike VM は、自分のステップを数える）
    it "stops just at the limit" $ do
      let byVM limit = fmap (fmap matchText)
            (fst (searchCountingBy scanVMST limit (surely "abc") "abc" 0))
      byVM 3 `shouldBe` Left (GaveUp 3)
      byVM 4 `shouldBe` Right (Just "abc")
    -- a long text: no stack of Haskell's grows with it
    -- 長い文字列：Haskell のスタックが、それにつれて伸びることはない
    it "goes through 100000 characters" $ do
      let t = T.replicate 50000 "ab" <> "c"
      fmap matchEnd (find (surely "(?:a|b)*c") t) `shouldBe` Just 100001
    -- the window of the story
    -- 物語の窓口
    it "checks the name field" $ do
      checkName "Mira Ruby" `shouldBe` Right True
      checkName "Mira Ruby!" `shouldBe` Right False
      checkNameSlowly nameField `shouldBe` Left (GaveUp windowLimit)
      -- from the linear-time chapter on, the Pike VM answers
      -- 線形時間の章からは、Pike VM が答える
      checkName nameField `shouldBe` Right False
  -- ANCHOR_END: vm

  -- ANCHOR: twovms
  describe "the VM with ST / ST の VM" $ do
    -- the same answer, and the same steps used, as the pure VM's, with
    -- any limit (with no limit, too)
    -- 純粋な VM と、同じ答え、同じステップ数。どんな上限でも（上限なしでも）
    prop "agrees with the pure VM, step for step" $
      forAll (genTreeRefs [Greedy, Lazy, Possessive] 2) $ \tr ->
        forAll (resize 12 genLines) $ \t ->
        forAll (sublistOf [Multiline, DotAll, Caseless]) $ \opts ->
        forAll (elements [0, 1, 10, 100, 300, maxBound]) $ \limit ->
          case compileWith opts (render tr) of
            Left e   -> counterexample (show e) False
            Right re ->
              let st = searchCountingBy scanVMST limit re t 0
              in  agreeWithin (st, st)
                    ( searchCountingBy scanVM limit re t 0
                    , searchCountingBy scanVMSTFresh limit re t 0 )
    -- findAll's other search: a match that is not empty, from a place
    -- findAll のもう1つの探し方：その場所から、空でない一致
    prop "agrees on a match that is not empty" $
      forAll (genTreeRefs [Greedy, Lazy, Possessive] 2) $ \tr ->
        forAll (resize 12 genLines) $ \t ->
        forAll (chooseInt (0, T.length t)) $ \from ->
          let re = surely (render tr)
          in  nonEmptyWithinBy scanVMST 300 re t from
                === nonEmptyWithinBy scanVM 300 re t from
    -- fewer steps than the chapter before (1969 and 8757): no mark
    -- and no ifstill in the loop
    -- 前の章（1969 と 8757）より少ない。輪に mark と ifstill がない
    it "takes the same steps on the name field" $
      [ snd (searchCountingBy vm maxBound
               (everywhere (surely "^(\\w+\\s?)+$")) field 0)
      | vm <- [scanVM, scanVMST]
      , n <- [2, 3]
      , let field = T.unwords (take n ["Mira", "Ruby", "Lam"]) <> "!" ]
        `shouldBe` [1268, 5624, 1268, 5624]
    -- the chapter's examples, through all three VMs: going back must
    -- put back what a branch, a group or a look wrote (each answer was
    -- checked with pcre2test 10.49)
    -- 章の例を、3つの VM に通す：戻るときは、枝・グループ・「見る」ものが
    -- 書いたものを書き戻す（答えは、どれも pcre2test 10.49 で確かめた）
    -- (every place: looking first would skip the VMs when the text
    -- lacks a needed character, and then nothing is undone at all; and
    -- a limit, so that a VM that forgets to undo gives a wrong answer
    -- instead of going on for ever)
    -- （全部の場所で。先に見ると、要る文字のない文字列では VM が動かず、
    -- 何も取り消さない。上限も付ける。取り消し忘れた VM が、いつまでも
    -- 回らずに、まちがった答えを出すように）
    let undone p t answer = it (show (p, t)) $
          [ fmap (fmap groups)
              (fst (searchCountingBy vm 1000000
                      (everywhere (surely p)) t 0))
          | vm <- [scanVM, scanVMST, scanVMSTFresh] ]
            `shouldBe` replicate 3 (Right answer)
    undone "(a|ab)c" "abc" (Just [Just "ab"])
    undone "(a|ab)(c|bcd)(d*)" "abcd" (Just [Just "a", Just "bcd", Just ""])
    undone "(?>(a+))b|(a+)c" "aac" (Just [Nothing, Just "aa"])
    undone "(?=(\\w+))\\w" "Mira" (Just [Just "Mira"])
    undone "(?!(a)b)\\w" "ac" (Just [Nothing])
    undone "b|(a)c" "ac" (Just [Just "a"])
    undone "(a){2}b|aa." "aac" (Just [Nothing])
    -- what a place that failed wrote is put back before the next place,
    -- and \K's start, too
    -- 失敗した場所が書いたものは、次の場所の前に書き戻す。\K の始まりも
    undone "b|(a)c" "ab" (Just [Nothing])
    -- the mark of a repeat, written and then undone (the Pike VM runs
    -- this pattern, so only this table tries it on the backtracking VMs)
    -- くり返しの印を書いて、取り消す（このパターンは Pike VM が動かすので、
    -- バックトラックの VM で試すのは、この表だけ）
    undone "(?:a*)*b" "aaac" Nothing
    undone "(a|)*b" "aab" (Just [Just ""])
    it "puts back \\K's start when a branch fails" $
      [ fmap (fmap matchText)
          (fst (searchCountingBy vm 1000000
                  (everywhere (surely "a\\Kb|ac")) "ac" 0))
      | vm <- [scanVM, scanVMST, scanVMSTFresh] ]
        `shouldBe` replicate 3 (Right (Just "ac"))
  -- ANCHOR_END: twovms

  -- ANCHOR: pike
  describe "the Pike VM / Pike VM" $ do
    -- the engine compile chose, and why
    -- compile が選んだエンジンと、そのわけ
    it "chooses the Pike VM when it can (bounded, from this chapter)" $ do
      map (engine . surely)
        [ "^(\\w+\\s?)+$", "(a+)+b", "\\bcolou?r\\b", "(a|)*\\K." ]
        `shouldBe` replicate 4 Bounded
      map (engine . surely)
        [ "(a)\\1", "a(?=b)", "(?<=a)b", "(?>a+)b", "a++", "\\((?:a|(?R))\\)" ]
        `shouldBe` replicate 6 Backtracking
    it "says no with Linear, naming the instruction" $
      map safeCompile userPatterns `shouldSatisfy` \case
        [Right _, Right _, Left (NotLinear "ref 1"), Left (NotLinear "fence")]
          -> True
        _ -> False
    -- ANCHOR: pikeagree
    -- the same answer as the backtracking VM, groups and \K too, with
    -- the flags m, s and i
    -- バックトラックの VM と同じ答え。グループと \K も、フラグ m・s・i も
    prop "agrees with the backtracking VM" $
      forAll genTreeLinear $ \tr ->
        forAll (resize 12 genLines) $ \t ->
        forAll (sublistOf [Multiline, DotAll, Caseless]) $ \opts ->
          case compileWith (Linear : opts) (render tr) of
            Left e   -> counterexample (show e) False
            Right re ->
              fst (searchCountingBy scanPike maxBound re t 0)
                === fst (searchCountingBy scanVMST maxBound re t 0)
    -- ANCHOR_END: pikeagree
    prop "agrees on findAll, and on a match that is not empty" $
      forAll genTreeLinear $ \tr ->
        forAll (resize 12 genLines) $ \t ->
        forAll (chooseInt (0, T.length t)) $ \from ->
          let re = surely (render tr)
          in  findAll re t === findAll (backtracking re) t
                .&&. nonEmptyWithinBy scanPike maxBound re t from
                       === nonEmptyWithinBy scanVMST maxBound re t from
    prop "keeps to the limit" $
      forAll genTreeLinear $ \tr ->
        forAll (resize 12 genLines) $ \t ->
        forAll (chooseInt (0, 300)) $ \limit ->
          let re = surely (render tr)
          in  case searchCountingBy scanPike limit re t 0 of
                (Left gaveUp, used) ->
                  label "gave up" $
                    gaveUp === GaveUp limit .&&. used === limit
                (Right m, used) ->
                  label "answered" $
                    m === find re t .&&. property (used <= limit)
    -- ANCHOR: pikesteps
    -- one more a, the same few steps more (not twice)
    -- a が1つ増えると、同じ数だけステップ数が増える（2倍ではない）
    it "takes the same few steps more for one more a" $ do
      let steps = [ stepsWith PikeVM "(a+)+b" (T.replicate n "a" <> "c")
                  | n <- [10 .. 13] ]
      steps `shouldBe` [64, 70, 76, 82]
      zipWith (-) (drop 1 steps) steps `shouldBe` [6, 6, 6]
    it "answers on the name field, with any number of names" $ do
      [ stepsWith PikeVM "^(\\w+\\s?)+$" (fieldOf n) | n <- [2 .. 7] ]
        `shouldBe` [82, 115, 148, 190, 232, 274]
      find wordsOnly (fieldOf 10000) `shouldBe` Nothing
    -- ANCHOR_END: pikesteps
    -- the empty round of a repeat sets the group, as in PCRE2
    -- くり返しの空の回もグループを書く（PCRE2 と同じ）
    it "keeps the rules of empty rounds" $ do
      fmap groups (find (surely "(a|)*b") "aab")
        `shouldBe` Just [Just ""]
      fmap groups (find (surely "(a|b|)+?c") "abc")
        `shouldBe` Just [Just "b"]
      fmap groups (find (surely "(?:(a)|b)*") "ab")
        `shouldBe` Just [Just "a"]
    -- once a match is kept, no new thread starts: the b on the right
    -- does not take the place of the a, while bbbc is still tried
    -- 一致を覚えたら、新しいスレッドは始めない：bbbc を試しているあいだに、
    -- 右の b が a と入れ替わることはない
    it "starts no new match once it has one" $ do
      fmap matchText (find (surely "a(?:bbbc)?|b") "abbx")
        `shouldBe` Just "a"
      map matchText (findAll (surely "a(?:bbbc)?|b") "abbx")
        `shouldBe` ["a", "b", "b"]
    -- repeats in a row that can take nothing: only the marks of the
    -- repeat a thread is in are in its state, so the steps grow with
    -- the repeats, not twice for each (they were 152, 2552, 655352)
    -- 何も食べずに済むくり返しを並べる：状態に入る印は、スレッドがいる
    -- くり返しのものだけなので、ステップ数はくり返しの数に比例する。1つごとに
    -- 倍にはならない（前は 152・2552・655352 だった）
    it "takes steps in proportion to the repeats in a row" $ do
      let row k = T.concat [ "(?:" <> T.singleton c <> "?)*"
                           | c <- take k ['a' ..] ] <> "!"
      [ stepsWith PikeVM (row k) "!" | k <- [4, 8, 16] ]
        `shouldBe` [38, 74, 146]
  -- ANCHOR_END: pike

  -- ANCHOR: prefilter
  describe "looking first / 先に探す" $ do
    -- what it learns from a pattern: like pcre2test's /I
    -- パターンから調べること：pcre2test の /I と同じように
    it "knows where a match can start, and what it needs" $
      map describePrefilter
        [ "Room (\\d+)", "\\b\\d{4}-\\d{2}-\\d{2}\\b", "^(\\w+\\s?)+$"
        , "colou?r|grey", "(\\w+)@(\\w+)\\.com", "(a+)*b", "x*"
        , "(?i)dragon", "(?=\\d)\\w+" ]
        `shouldBe`
          -- (the needed characters are sorted, from the chapter on
          -- measuring)
          -- （必ず要る文字は、測って比べる章から、並べ替えてある）
          [ ("prefix \"Room \"", "\" Rmo\"")
          , ("one of \\d", "\"-\"")
          , ("only the first place", "\"\"")
          , ("one of c g", "\"r\"")
          -- (from the chapter on learning from other lands: a text
          -- inside to step back from, and a pattern of texts only)
          -- （よその国に学ぶ章から：戻る内側の文字列と、文字列だけの
          -- パターン）
          , ("\\w+, then \"@\"", "\".@cmo\"")
          , ("one of a b", "\"b\"")
          , ("anywhere", "\"\"")
          , ("only 64 texts: \"DRAGON\" ... \"dragon\"", "\"\"")
          , ("one of \\d", "\"\"") ]
    -- the VM is handed fewer places
    -- VM に渡す場所が減る
    it "hands the VM only the places worth trying" $ do
      triedPlaces "Room (\\d+)" records `shouldBe` [135]
      triedPlaces "(a+)*b" (T.replicate 70 "a" <> "c") `shouldBe` []
      triedPlaces "^a" "aaa" `shouldBe` [0]
      stepsOf "(a+)+b" (T.replicate 30 "a" <> "c") `shouldBe` 0
      stepsOf "(\\w+)@(\\w+)\\.com" (archive 1000) `shouldBe` 0
    -- what is inside a negative look is not needed; ^a|b may start
    -- anywhere (only one branch is anchored)
    -- 否定の「見る」ものの中は、要らない。^a|b は、どこでも始まりうる
    -- （頭に固定されているのは、片方の枝だけ）
    it "says fewer, not more" $ do
      needed (prefilter (surely "x(?!yz)")) `shouldBe` "x"
      start (prefilter (surely "^a|b")) `shouldBe` Anywhere
      fmap matchText (find (surely "^a|b") "ab") `shouldBe` Just "a"
      map matchText (findAll (surely "^a|b") "bab") `shouldBe` ["b", "b"]
    -- the same answers as trying every place; only a search that gave
    -- up, or went round, may now find its answer
    -- 全部の場所を試したときと同じ答え。あきらめた探しものと、回った
    -- 探しものだけが、答えを見つけることがある
    prop "finds what trying every place finds" $
      forAll (oneof [ genTreeRefs [Greedy, Lazy, Possessive] 2
                    , genTreeCalls ]) $ \tr ->
        forAll (resize 12 genLines) $ \t ->
        forAll (chooseInt (0, T.length t)) $ \from ->
          let re = surely (render tr)
          in  counterexample (T.unpack (render tr)) $
                case searchWithin 20000 (everywhere re) t from of
                  Right m -> searchWithin 20000 re t from === Right m
                  Left _  -> label "gave up" (property True)
    prop "finds all that trying every place finds" $
      forAll (genTreeRefs [Greedy, Lazy] 2) $ \tr ->
        forAll (resize 12 genLines) $ \t ->
          let re = surely (render tr)
          -- with a limit, as the first one: a pattern that doubles
          -- would throw GaveUp, not show a counterexample
          -- 1つ目と同じく上限つきで。倍々に遅いパターンだと、反例ではなく
          -- GaveUp を投げてしまう
          in  case findAllWithin 20000 (everywhere re) t of
                Right ms -> findAllWithin 20000 re t === Right ms
                Left _   -> label "gave up" (property True)
    -- KMP finds the same places as Text's search
    -- KMP は、Text の検索と同じ場所を見つける
    prop "finds the same places with KMP and with Text's search" $
      forAll genText $ \t ->
        forAll genText $ \needle ->
          let c = cursorAtStart t
          in  map at (kmpPlaces needle c) === map at (textPlaces needle c)
    prop "finds the same with KMP" $
      forAll genText $ \t ->
        forAll (genText `suchThat` ((>= 2) . T.length)) $ \needle ->
          let re = surely (escape needle <> "(.?)")
          in  findAll (byKmp re) t === findAll re t
    -- what we look for overlaps itself: every place is found
    -- 探すものが自分と重なっても、全部の場所が見つかる
    it "finds places that overlap" $ do
      map at (textPlaces "aa" (cursorAtStart "aaaa")) `shouldBe` [0, 1, 2]
      map at (kmpPlaces "aa" (cursorAtStart "aaaa")) `shouldBe` [0, 1, 2]
      map at (kmpPlaces "abab" (cursorAtStart "xababab"))
        `shouldBe` [1, 3]
    -- the empty word starts at every place, the end too (as T.breakOn
    -- would not tell: it does not take an empty word)
    -- 空の語は、どの場所でも始まる。終わりでも（T.breakOn は空の語を
    -- 受け取らない）
    it "finds the empty word everywhere" $ do
      map at (textPlaces "" (cursorAtStart "ab")) `shouldBe` [0, 1, 2]
      map at (kmpPlaces "" (cursorAtStart "ab")) `shouldBe` [0, 1, 2]
      map at (kmpPlaces "" (cursorAtStart "")) `shouldBe` [0]
    it "makes KMP's table as the chapter on strings did" $
      toList (kmpTable "abcabd") `shouldBe` [0, 0, 0, 1, 2, 0]
  -- ANCHOR_END: prefilter

  -- ANCHOR: cursortests
  describe "the cursor in bytes / バイトのしおり" $ do
    -- the same as counting from the head with Text's functions
    -- Text の関数で頭から数えたのと同じ
    prop "knows what is behind and ahead" $
      forAll genText $ \t ->
        forAll (chooseInt (0, T.length t)) $ \n ->
          case cursorAt t n of
            Nothing -> property False
            Just c  ->
              rest c === T.drop n t
                .&&. before c === lastOf (T.take n t)
                .&&. byte c === lengthWord8 (T.take n t)
    prop "steps back as cursorAt counts" $
      forAll genText $ \t ->
        forAll (chooseInt (0, T.length t)) $ \n ->
          forAll (chooseInt (0, n + 2)) $ \k ->
            (cursorAt t n >>= back k) === cursorAt t (n - k)
    prop "takes the text between two cursors" $
      forAll genText $ \t ->
        forAll (chooseInt (0, T.length t)) $ \i ->
          forAll (chooseInt (i, T.length t)) $ \j ->
            (taken <$> cursorAt t i <*> cursorAt t j)
              === Just (T.take (j - i) (T.drop i t))
    -- stepOver jumps the characters of what it steps over, and their
    -- bytes: a text of 日 has three bytes for each character
    -- stepOver は、飛び越えるものの文字の数とバイトの数だけ飛ぶ：日の
    -- 文字列は、1文字が3バイト
    prop "steps over as cursorAt counts" $
      forAll genText $ \t ->
        forAll (chooseInt (0, T.length t)) $ \n ->
          forAll genText $ \p ->
            (cursorAt t n >>= stepOver p)
              === case T.stripPrefix p (T.drop n t) of
                    Just _  -> cursorAt t (n + T.length p)
                    Nothing -> Nothing
    it "finds \\1 again in characters of three bytes" $ do
      fmap matchText (find (surely "(日)\\1x") "日日x")
        `shouldBe` Just "日日x"
      fmap matchText (find (surely "(日本)\\1語") "日本日本語")
        `shouldBe` Just "日本日本語"
    it "counts 日本語 in characters and in bytes" $ do
      fmap byte (cursorAt "日本語" 2) `shouldBe` Just 6
      fmap rest (cursorAt "日本語" 2) `shouldBe` Just "語"
      fmap (fmap byte . back 1) (cursorAt "日本語" 2)
        `shouldBe` Just (Just 3)
  -- ANCHOR_END: cursortests

  -- ANCHOR: looptests
  describe "loops with no marks / 印のない輪" $ do
    -- a loop whose body always takes a character needs no mark
    -- 中身が必ず1文字以上食べる輪には、印が要らない
    it "compiles a*b with no mark" $
      listing (program (unpossessed (surely "a*b"))) `shouldBe` T.unlines
        [ "  0  split 1, 3", "  1  take a", "  2  split 1, 3"
        , "  3  take b", "  4  match" ]
    -- half the steps for a*b: two instructions for each a, not four
    -- a*b のステップ数は半分：a 1つに、4命令ではなく2命令
    it "takes fewer steps" $ do
      stepsPlain Backtracking "a*b" "aaaab" `shouldBe` 12
      stepsPlain Backtracking "a*b" (T.replicate 10000 "a" <> "b")
        `shouldBe` 20004
      stepsPlain Backtracking "^(\\w+\\s?)+$" (fieldOf 5) `shouldBe` 166401
    it "keeps the marks where a round may take nothing" $
      [ "mark" `T.isInfixOf` listing (program (surely p))
      | p <- ["a*", "(?:ab)+", "(\\w+\\s?)+", "(a|)*", "(?:a?b?)*", "(?:\\b)*"
             -- a call, a back reference and a look may take nothing
             -- 呼び出し・後方参照・「見る」ものは、何も食べないことがある
             , "(a|)(?1)*", "(a|)\\1*", "(?:(?=a))*" ] ]
        `shouldBe` [False, False, False, True, True, True, True, True, True]
    it "stops a round of a call that took nothing" $
      fmap (fmap matchText) (findWithin 100000 (surely "(a|)(?1)*b") "b")
        `shouldBe` Right (Just "b")
    -- the narrowing of the needed characters comes to an end
    -- 必ず要る文字の絞り込みが、終わる
    it "finds the needed characters of a*abc" $
      map describePrefilter ["a*abc", "a+ab"]
        `shouldBe` [("one of a", "\"abc\""), ("one of a", "\"ab\"")]
  -- ANCHOR_END: looptests

  -- ANCHOR: possesstests
  describe "possessive loops / 所有的な輪" $ do
    it "makes a*b one takeall" $
      listing (program (surely "a*b")) `shouldBe` T.unlines
        [ "  0  takeall a", "  1  take b", "  2  match" ]
    it "makes a loop possessive only where giving back cannot help" $
      [ "takeall" `T.isInfixOf` listing (program (surely p))
      | p <- [ "a*b", "\\d+ gold", "[^\"]*\"", "(?i)a+B"
             , "a*a", "\\w+\\s?$", "(a+)+b", "a*\\b", "a*?b", "(?i)a+A"
             -- only the loop minds no case: A fits it; \w fits a
             -- 輪だけが大文字・小文字を見ない：A が合う。\w は a に合う
             , "(?i:a+)A", "\\w+a" ] ]
        `shouldBe` [ True, True, True, True, False, False, False, False, False
                   , False, False, False ]
    -- a takeall is one step for each character, and one for itself
    -- takeall は、1文字に1ステップと、自分の1ステップ
    it "takes fewer steps" $ do
      stepsWith Backtracking "a*b" "aaaab" `shouldBe` 7
      stepsWith Backtracking "a*b" (T.replicate 10000 "a" <> "b")
        `shouldBe` 10003
    -- the same answers as the program with no possessive loops
    -- 所有的な輪のないプログラムと、同じ答え
    prop "gives the same answers as the plain program" $
      forAll (genTreeRefs [Greedy, Lazy, Possessive] 2) $ \tr ->
        forAll (resize 12 genLines) $ \t ->
          let re = surely (render tr)
          in  findAll (backtracking re) t === findAll (backtracking (unpossessed re)) t
  -- ANCHOR_END: possesstests

  -- ANCHOR: pikesttests
  describe "the Pike VM with ST / ST の Pike VM" $ do
    -- the same answers as the Pike VM of the linear-time chapter, and
    -- never more steps
    -- 線形時間の章の Pike VM と同じ答えで、ステップ数は多くならない
    prop "agrees with the Pike VM, in fewer steps or as many" $
      forAll genTreeLinear $ \tr ->
        forAll (resize 12 genLines) $ \t ->
        forAll (sublistOf [Multiline, DotAll, Caseless]) $ \opts ->
          case compileWith (Linear : opts) (render tr) of
            Left e   -> counterexample (show e) False
            Right re ->
              let (old, n) = searchCountingBy scanPike maxBound re t 0
                  (new, k) = searchCountingBy scanPikeST maxBound re t 0
              in  new === old .&&. property (k <= n)
    prop "agrees on a match that is not empty" $
      forAll genTreeLinear $ \tr ->
        forAll (resize 12 genLines) $ \t ->
        forAll (chooseInt (0, T.length t)) $ \from ->
          let re = surely (render tr)
          in  nonEmptyWithinBy scanPikeST maxBound re t from
                === nonEmptyWithinBy scanPike maxBound re t from
    it "takes as many steps as the Pike VM on the name field" $
      [ stepsWith PikeVM "^(\\w+\\s?)+$" (fieldOf n) | n <- [2 .. 7] ]
        `shouldBe` [82, 115, 148, 190, 232, 274]
    -- the chapter's examples, through the four VMs by name (find would
    -- end within the budget on the backtracking VM): a takeall stays
    -- where it is while it eats, groups and \K
    -- 章の例を、4つの VM に名指しで通す（find だと、予算のうちに
    -- バックトラックの VM で終わる）：takeall は食べるあいだ、そこに
    -- とどまる。グループと \K も
    -- (the whole Match: the places of the groups too, not only their
    -- text)
    -- （Match まるごと：グループの文字列だけでなく、場所も）
    let byAll p t answer = it (show (p, t)) $ do
          let byVM vm = fst (searchCountingBy vm maxBound (surely p) t 0)
              found = map byVM [scanVM, scanVMST, scanPike, scanPikeST]
          map (fmap (fmap (\m -> (matchText m, groups m)))) found
            `shouldBe` replicate 4 (Right answer)
          found `shouldBe` replicate 4 (byVM scanVM)
    byAll "a*b" "aaab" (Just ("aaab", []))
    byAll "\\d+ gold" "12 345 gold" (Just ("345 gold", []))
    byAll "(\\w+)@(\\w+)" "to lam@ghc"
      (Just ("lam@ghc", [Just "lam", Just "ghc"]))
    byAll "a\\Kb+c" "xabbc" (Just ("bbc", []))
    -- repeats inside repeats that can take nothing: a state is an
    -- instruction with the marks just here, so there are more states
    -- than instructions, and the stack of things to do must grow (with
    -- a stack of four for each instruction, 24 deep wrote past its end)
    -- 何も食べずに済むくり返しの入れ子：状態は「命令と、ちょうどここにある
    -- 印」なので、命令より多い。やることのスタックは伸びなければならない
    -- （命令1つに4つぶんのままだと、24 段で配列の端を越えて書いた）
    it "goes deep into repeats that can take nothing" $ do
      let nested n = T.replicate n "(?:" <> "a?" <> T.replicate n ")*"
                       <> "b"
          byST n  = fst (searchCountingBy scanPikeST 1000000
                           (surely (nested n)) "aacb" 0)
          byOld n = fst (searchCountingBy scanPike 1000000
                           (surely (nested n)) "aacb" 0)
      map byST [4, 17, 24, 32] `shouldBe` map byOld [4, 17, 24, 32]
      fmap (fmap matchText) (findWithin 100000 (surely (nested 24)) "aacb")
        `shouldBe` Right (Just "b")
  -- ANCHOR_END: pikesttests

  -- ANCHOR: switchtests
  describe "switching engines / エンジンの乗り換え" $ do
    -- (a pattern made at random can be too much for the backtracking
    -- VM alone: then there is nothing to compare with)
    -- （でたらめに作ったパターンは、バックトラックの VM だけでは手に
    -- 負えないことがある。そのときは、くらべる相手がない）
    prop "agrees with the backtracking VM" $
      forAll genTreeLinear $ \tr ->
        forAll (resize 12 genLines) $ \t ->
          let re = surely (render tr)
          in  case findWithin defaultLimit (backtracking re) t of
                Left _  -> discard
                Right m -> find re t === m
    -- the budget: twice the instructions, for each byte and the end
    -- 予算：命令の数の2倍を、バイトごとと終わりのぶん
    it "gives the backtracking VM a budget" $
      fmap (budgetFor (program wordsOnly)) (cursorAt (fieldOf 5) 0)
        `shouldBe` Just (2 * length (instructions (program wordsOnly)) * 24)
    it "switches to the Pike VM on the name field" $ do
      checkName (fieldOf 5) `shouldBe` Right False
      find wordsOnly (fieldOf 10000) `shouldBe` Nothing
      snd (searchCountingBy scanSwitching maxBound wordsOnly (fieldOf 5) 0)
        `shouldBe` 647
      stepsOf "a*b" (T.replicate 10000 "a" <> "b") `shouldBe` 10003
    prop "races to the same answer" $
      forAll genTreeLinear $ \tr ->
        forAll (resize 12 genLines) $ \t ->
          let re = surely (render tr)
          in  ioProperty ((=== find re t) <$> findRacing re t)
    -- the budget is at most a quarter of the limit: on a long text the
    -- Pike VM still has the steps to answer (it was GaveUp from 377,000
    -- bytes on, with the budget paid out of the whole limit)
    -- 予算は多くても上限の4分の1：長い文字列でも、Pike VM が答えるだけの
    -- ステップ数が残る（上限からまるごと払うと、37.7 万バイトから GaveUp）
    it "answers a long text, as the Pike VM alone does" $
      find wordsOnly (fieldOf 100000) `shouldBe` Nothing
    -- the backtracking VM runs out and steps aside; the Pike VM finds !
    -- バックトラックの VM は尽きて脇によけ、Pike VM が ! を見つける
    it "lets the Pike VM win when the backtracking VM runs out" $ do
      found <- findRacingWithin 100000 (surely "^(\\w+\\s?)+$|!") (fieldOf 8)
      fmap matchText found `shouldBe` Just "!"
    -- findAll shares one budget among all its searches: the same
    -- matches as the backtracking VM alone, and a walk over many short
    -- lines that lose their way stays linear (with a new budget for
    -- each match it took 10 seconds for 52.8 KB)
    -- findAll は、全部の探しもので予算を1つ分け合う：バックトラックの VM
    -- だけと同じ一致で、迷う短い行が多くても、歩きは線形のまま（一致の
    -- たびに新しい予算だと、52.8 KB に 10 秒かかった）
    prop "finds all with one budget, as the backtracking VM does" $
      forAll genTreeLinear $ \tr ->
        forAll (resize 12 genLines) $ \t ->
          let re = surely (render tr)
          in  findAll re t === findAll (backtracking re) t
    it "walks many lines that lose their way in linear time" $ do
      let line = T.unwords (replicate 12 "Mira") <> " !\nRuby;\n"
          t = T.replicate 800 line
      done <- timeout 5000000
                (evaluate (length (findAll (surely "(?m)^(\\w+ ?)+;$") t)))
      done `shouldBe` Just 800
      -- findAllWithin too: the limit is for each search, the budget is
      -- for the walk
      -- findAllWithin も：上限は1つを探すごと、予算は歩きの全体で
      bounded <- timeout 5000000 (evaluate (fmap length
                  (findAllWithin defaultLimit (surely "(?m)^(\\w+ ?)+;$") t)))
      bounded `shouldBe` Just (Right 800)
  -- ANCHOR_END: switchtests

  -- ANCHOR: boundedtests
  describe "remembering where it has been / 通った所を覚える" $ do
    -- the same answers as the backtracking VM, where it can run (to
    -- compare with, the Pike VM: it has the same answers, and never
    -- takes too long on a pattern made at random)
    -- 動かせるところでは、バックトラックの VM と同じ答え（くらべる相手は
    -- Pike VM。答えは同じで、でたらめに作ったパターンでも時間がかかり
    -- すぎない）
    prop "agrees with the backtracking VM" $
      forAll genTreeLinear $ \tr ->
        forAll (resize 12 (oneof [genLines, genText])) $ \t ->
        forAll (sublistOf [Multiline, DotAll, Caseless]) $ \opts ->
          case compileWith opts (render tr) of
            Left e   -> counterexample (show e) False
            Right re ->
              canBound (program re) ==>
                let answer vm = fst (searchCountingBy vm maxBound re t 0)
                in  answer scanBounded === answer scanPikeST
                      .&&. answer scanBoundedAtTheDoor === answer scanPikeST
    prop "agrees on a match that is not empty" $
      forAll genTreeLinear $ \tr ->
        forAll (resize 12 (oneof [genLines, genText])) $ \t ->
        forAll (chooseInt (0, T.length t)) $ \from ->
          let re = surely (render tr)
          in  canBound (program re) ==>
                nonEmptyWithinBy scanBounded maxBound re t from
                  === nonEmptyWithinBy scanPikeST maxBound re t from
    -- every pair once: the steps grow in a line with the name field
    -- どの組も1度だけ：名前の欄が長くなっても、ステップ数はまっすぐ増える
    it "takes few steps on the name field" $
      [ stepsWith Bounded "^(\\w+\\s?)+$" (fieldOf n) | n <- [2 .. 7] ]
        `shouldBe` [90, 126, 162, 208, 254, 300]
    it "is what find uses on a short text" $ do
      stepsOf "^(\\w+\\s?)+$" (fieldOf 5) `shouldBe` 185
      find wordsOnly (fieldOf 10000) `shouldBe` Nothing
    it "takes only short texts" $ do
      canBound (program wordsOnly) `shouldBe` True
      canBound (program (surely "(a|)*")) `shouldBe` False
      fmap (boundedFits (program wordsOnly)) (cursorAt (fieldOf 5) 0)
        `shouldBe` Just True
      fmap (boundedFits (program wordsOnly)) (cursorAt (fieldOf 100000) 0)
        `shouldBe` Just False
  -- ANCHOR_END: boundedtests

  -- ANCHOR: guildtests
  describe "the guild's sales log / ギルドの売り上げのログ" $ do
    -- the same text and the same counts as the other languages
    -- (code/langs/regex-benchmarks/)
    -- ほかの言語と同じ文字列、同じ件数（code/langs/regex-benchmarks/）
    it "is the same book as the other languages'" $ do
      guildBook 3 `shouldBe` T.unlines
        [ "2026-11-01 00:00 Mira sold 1 herbs to Ruby for 0 gold "
            <> "<mira@guild.example>"
        , "2026-11-02 01:07 Ruby sold 2 potions to Perl for 37 gold"
        , "2026-11-03 02:14 Lam sold 3 swords to Go for 74 gold" ]
      T.length (guildBook 20000) `shouldBe` 1183102
    it "counts what the other languages count" $
      [ (length ms, sum [read (T.unpack g) | Just g <- map (group 2) ms])
      | p <- [ "\\d{4}-\\d{2}-\\d{2}", "[\\w.+-]+@[\\w-]+\\.[\\w.-]+"
             , "Mira|Ruby|Lam|GHC|Perl|Rust|Python|Go", "(?i)perl"
             , "(\\w+) sold (\\d+) (\\w+)" ]
      , let ms = findAll (surely p) (guildBook 20000) ]
        `shouldBe` [ (20000, 0), (2858, 0), (40000, 0), (5357, 0)
                   , (20000, 99993 :: Int) ]
    it "agrees with pcre2 on the book" $
      let mail = Pcre2.match "[\\w.+-]+@[\\w-]+\\.[\\w.-]+" :: Text -> [Text]
      in  length (mail (guildBook 2000)) `shouldBe` 286
  -- ANCHOR_END: guildtests

  -- ANCHOR: walktests
  describe "findAll with a cursor / しおりで歩く findAll" $ do
    prop "finds what the walk of the chapter before found" $
      forAll (genTreeRefs [Greedy, Lazy, Possessive] 2) $ \tr ->
        forAll (resize 12 genLines) $ \t ->
          let re = surely (render tr)
          in  findAll re t === findAllSlowly re t
    it "finds every entry of a long tally" $
      length (findAll (surely "\\d+") (tallyOf 20000)) `shouldBe` 20000
  -- ANCHOR_END: walktests

  -- ANCHOR: recursion
  describe "calls and recursion / 呼び出しと再帰" $ do
    -- each answer is pcre2test 10.49's, as the meter writes it
    -- 答えは、どれも pcre2test 10.49 のもの。メーターと同じ形で書く
    -- the answer of pcre2test, by the engine (the VM with ST); and the
    -- pure VM and the continuations give the same
    -- pcre2test の答えを、エンジン（ST の VM）で。純粋な VM と継続も同じ答え
    let same p t answer = it (show (p, t)) $ do
          judge (TestCase 0 p "" t answer) `shouldBe` Pass
          let re = surely p
              byVM vm = fmap (fmap allGroups)
                             (fst (searchCountingBy vm maxBound re t 0))
          byVM scanVM `shouldBe` byVM scanVMST
          cont <- try (evaluate (fmap allGroups (searchFromCont re t 0)))
          either (\(e :: GaveUp) -> Left e) Right cont
            `shouldBe` byVM scanVMST
        loops = "Failed: error -52: nested recursion at the same subject\
                \ position"
    same "\\((?:[^()]++|(?R))*\\)" "x(a(b)c)y" [" 0: (a(b)c)"]
    same "\\((?:[^()]++|(?R))*\\)" "((()" [" 0: ()"]
    same "\\((?:[^()]++|(?R))*\\)" "(ab(cd)ef)" [" 0: (ab(cd)ef)"]
    same "(\\((?:[^()]++|(?1))*\\))" "x(a(b)c)y"
      [" 0: (a(b)c)", " 1: (a(b)c)"]
    same "^(.)(\\1|a(?2))" "bab" [" 0: bab", " 1: b", " 2: ab"]
    same "(sens|respons)e and (?1)ibility" "sense and responsibility"
      [" 0: sense and responsibility", " 1: sens"]
    same "^((.)(?1)\\2|.?)$" "abcba" [" 0: abcba", " 1: abcba", " 2: a"]
    same "^((.)(?1)\\2|.?)$" "abba" [" 0: abba", " 1: abba", " 2: a"]
    same "^((.)(?1)\\2|.?)$" "abca" ["No match"]
    same "(?R)" "abc" [loops]
    same "a|(?R)b" "xb" [loops]
    same "(a|(?1)b)" "abb" [" 0: a", " 1: a"]
    same "((?1)a|b)" "ba" [loops]
    same "(?1)(a)" "aa" [" 0: aa", " 1: a"]
    same "(a\\Kb)?c(?1)" "cab" [" 0: b"]
    same "(?<pn>\\((?:[^()]++|(?&pn))*\\))" "(x(y))"
      [" 0: (x(y))", " 1: (x(y))"]
    same "(?P<pn>\\((?:[^()]++|(?P>pn))*\\))" "(x(y))"
      [" 0: (x(y))", " 1: (x(y))"]
    same "\\g<1>-(\\d+)" "12-34" [" 0: 12-34", " 1: 34"]
    same "(\\d+)-\\g'1'" "12-34" [" 0: 12-34", " 1: 12"]
    same "(\\d+)-\\g<-1>" "12-34" [" 0: 12-34", " 1: 12"]
    same "(?+1)-(\\d+)" "12-34" [" 0: 12-34", " 1: 34"]
    same "(?<n>a){0}(?&n)b" "ab" [" 0: ab"]
    same "(a)(?1)\\1" "aaa" [" 0: aaa", " 1: a"]
    same "(?i:(?1))(abc)" "ABCabc" ["No match"]
    same "(?(DEFINE)(?<d>\\d+))(?&d)-(?&d)" "12-345" [" 0: 12-345"]
    same "(?(DEFINE)(?<d>a))(?&d)\\k<d>" "aa" ["No match"]
    same "(?(DEFINE)(?<a>x))+b" "b" [" 0: b"]
    same "(?R)*a" "aa" [loops]
    same "(a|b(?1))+" "bba" [" 0: bba", " 1: bba"]
    same "^(a|b(?1)c)$" "bbacc" [" 0: bbacc", " 1: bbacc"]
    same "(?|(a)|(b))(?1)" "ba" [" 0: ba", " 1: b"]
    same "x(?R)?y" "xxyy" [" 0: xxyy"]
    -- going back into a call: the call's own groups come back
    -- 呼び出しの中へ戻る：呼び出しの中のグループの値が戻ってくる
    same "(?(DEFINE)((.).*\\2))^(?1)x" "bxbxb" [" 0: bxbx"]
    -- an open group, and a call of 2 inside a call of 1
    -- 開いたグループと、1の呼び出しの中の2の呼び出し
    same ".((?R)?)" "aab" [" 0: aab", " 1: ab"]
    same "((?2))((?1))" "a" [loops]
    -- the flags of (?(DEFINE) ...) stay inside
    -- (?(DEFINE) ...) のフラグは、中だけ
    same "(?(DEFINE)(?i))a" "A" ["No match"]
    -- 22 calls deep, each one going back: the trail must not double at
    -- each return (it did, and ran out of memory)
    -- 22 段の呼び出しから、1段ずつ戻る：戻るたびに記録が倍になってはいけない
    -- （倍になって、メモリーを使い切っていた）
    same "^((a)(?1)?b)$" (T.replicate 22 "a" <> T.replicate 22 "b")
      [ " 0: " <> T.replicate 22 "a" <> T.replicate 22 "b"
      , " 1: " <> T.replicate 22 "a" <> T.replicate 22 "b", " 2: a" ]
    -- the same group at the same place, but the look made group 2 grow
    -- (a, aa, aaa): not a loop, and PCRE2 finds it
    -- 同じグループを同じ場所で呼ぶが、「見る」ものがグループ2を伸ばす
    -- （a・aa・aaa）：回り続けるのではないので、PCRE2 も見つける
    same "^(?<r>(?=(\\2a|a))(?:\\2$|(?&r)))$" "aaa"
      [" 0: aaa", " 1: aaa", " 2: a"]
    -- the program: the whole pattern, Match, then the subroutine
    -- プログラム：パターン全体、Match、そのあとにサブルーチン
    it "compiles a(?1)(b)" $
      listing (program (surely "a(?1)(b)")) `shouldBe` T.unlines
        [ "  0  take a", "  1  gosub (?1), 6", "  2  open 1", "  3  take b"
        , "  4  close 1", "  5  match", "  6  take b", "  7  return" ]
    -- a pattern with no call has the same program as before
    -- 呼び出しのないパターンは、前と同じプログラム
    it "leaves the other programs as they were" $
      stepsWith Backtracking "^(\\w+\\s?)+$" "Mira Ruby Lam!"
        `shouldBe` 5624
    -- going round at one place: the error, by find, findAll, findWithin
    -- 同じ場所で回る：find・findAll・findWithin のエラー
    -- findAll: an empty match, then going round at the same place; and
    -- at the end, nothing more is tried
    -- findAll：空の一致のあと、同じ場所で回る。終わりでは、それ以上探さない
    it "goes round after an empty match, but not at the end" $ do
      fmap (map matchText) (findAllWithin defaultLimit (surely "|(?R)b") "x")
        `shouldBe` Left (Looping 0 0)
      fmap (map matchText) (findAllWithin defaultLimit (surely "|(?R)b") "b")
        `shouldBe` Right ["", "b", ""]
    it "gives up on a recursion that goes round" $ do
      findWithin defaultLimit (surely "a|(?R)b") "xb"
        `shouldBe` Left (Looping 0 0)
      evaluate (find (surely "a|(?R)b") "xb") `shouldThrow` (== Looping 0 0)
      evaluate (length (findAll (surely "((?1)a|b)") "ba"))
        `shouldThrow` (== Looping 1 0)
      findWithin defaultLimit (surely "a|(?R)b") "ab"
        `shouldBe` Right (Just (Match "a" 0 1 [] mempty))
    -- PCRE2 stops when the place and how far it has read the text are
    -- the same; MiniRegex, when the place and the groups are. They
    -- agree here: (?!) reads nothing, and the call is not atomic
    -- PCRE2 は「場所と、文字列をどこまで読んだか」、MiniRegex は「場所と、
    -- グループの値」で止める。ここでは同じ：(?!) は何も読まない。呼び出しは
    -- アトミックでない
    it "stops where PCRE2 stops (pcre2test 10.49: error -52)" $ do
      findWithin defaultLimit (surely "(?1)(?!)|(|(?>(?1))y)") "a"
        `shouldBe` Left (Looping 1 0)
      findWithin defaultLimit (surely "(?1)x|(|(?1)y)") "a"
        `shouldBe` Left (Looping 1 0)
    -- ...and here they do not (see "Q. PCRE2 と MiniRegex は、同じ再帰を
    -- 止めますか？" in the chapter). x read the a, so PCRE2 goes on, and
    -- finds the empty match; MiniRegex stops
    -- ……ここではちがう（章の「Q. PCRE2 と MiniRegex は、同じ再帰を
    -- 止めますか？」）。x が a を読んだので、PCRE2 は進んで、空の一致を
    -- 見つける。MiniRegex は止める
    it "stops where PCRE2 finds the empty match (pcre2test: 0: and 1:)" $
      findWithin defaultLimit (surely "(?1)x|(|(?>(?1))y)") "a"
        `shouldBe` Left (Looping 1 0)
    -- .* has read the text to the end before the calls, so PCRE2 sees
    -- nothing new and stops (error -52; with disable_recurseloop_check
    -- it finds aaa); the groups grow, so MiniRegex goes on and finds it
    -- 呼ぶ前に .* が終わりまで読んだので、PCRE2 は何も変わらないと見て止める
    -- （error -52。disable_recurseloop_check を付けると aaa）。グループは
    -- 伸びるので、MiniRegex は進んで見つける
    it "finds aaa where PCRE2 stops (pcre2test: error -52)" $
      fmap (fmap allGroups)
           (findWithin defaultLimit
              (surely "^(?<r>(?=.*)(?=(\\2a|a))(?:\\2$|(?&r)))$") "aaa")
        `shouldBe` Right (Just ("aaa" :| ["aaa", "a"]))
    -- ANCHOR: agree
    -- the two VMs and the continuations agree, calls and all; the
    -- continuations throw what the VMs give back
    -- 2つの VM と継続が、呼び出しがあっても同じ答え。継続は、VM が返す
    -- ものを投げる
    -- (every place, as the continuations do: looking first can turn
    -- a loop into "not found", as in PCRE2)
    -- （継続と同じく全部の場所で。先に見ると、回るものが「見つからない」
    -- になることがある。PCRE2 と同じ）
    prop "the VMs and the continuations agree on calls" $
      forAll genTreeCalls $ \tr ->
        forAll (resize 10 genLines) $ \t ->
          let re = everywhere (surely (render tr))
              st = searchCountingBy scanVMST 20000 re t 0
          in  counterexample (T.unpack (render tr)) $
              st === searchCountingBy scanVM 20000 re t 0
                .&&. case fst st of
                  Left (GaveUp _) -> label "gave up" (property True)
                  answer -> ioProperty $ do
                    cont <- try (evaluate (searchFromCont re t 0))
                    let what = either (const "looped") (const "found") answer
                    pure $ label what (cont === answer)
    -- ANCHOR_END: agree
    -- and the real PCRE2 finds the same, when it does not give up
    -- 本物の PCRE2 も、あきらめなければ、同じものを見つける
    prop "finds what PCRE2 finds, with calls" $
      forAll (withCalls genTreeForPcre2 `suchThat` hasCalls) $ \tr ->
        forAll (resize 10 genLines) $ \t ->
          let p = render tr
              exact = Pcre2.Ucp <> Pcre2.NoStartOptimize
                        <> Pcre2.NoAutoPossess
          in  counterexample (T.unpack p) $
              case findWithin 20000 (surely p) t of
                Left (GaveUp _) -> label "MiniRegex gave up" True
                -- PCRE2 with its optimizations off: they look first at what
                -- a match needs, and may skip the places where it would
                -- run round, or change what a repeat gives back
                -- 最適化を止めた PCRE2 と：最適化は、一致に要るものを先に
                -- 見て、回るはずの場所を飛ばしたり、くり返しの返し方を変え
                -- たりする
                -- the two stop in different places (PCRE2 looks at how
                -- far it has read, MiniRegex at the groups): when only one
                -- stops, it is counted, not called a difference
                -- 2つは止める所がちがう（PCRE2 はどこまで読んだか、MiniRegex
                -- はグループの値を見る）。片方だけが止めたら、数えるだけで、
                -- ちがいとはしない
                Left (Looping _ _) -> ioProperty $ do
                  theirs <- try (evaluate (Pcre2.capturesOpt exact p t))
                  pure $ case theirs of
                    Left (_ :: SomeException) -> label "both looped" True
                    Right Nothing -> label "both found nothing" True
                    Right (Just _) -> label "only MiniRegex stopped" True
                Right m -> ioProperty $ do
                  theirs <- try (evaluate (Pcre2.capturesOpt exact p t))
                  pure $ case theirs of
                    Left (_ :: SomeException) ->
                      label "PCRE2 stopped or gave up" True
                    Right ts -> label "compared" (fmap allGroups m === ts)
    -- calls are written back, and read again
    -- 呼び出しも書き戻して、読み直せる
    prop "reads back calls" $
      forAll genTreeCalls $ \tr -> parsePattern [] (render tr) === Right tr
  -- ANCHOR_END: recursion

  -- ANCHOR: callerrors
  describe "wrong calls, like PCRE2 10.49 / まちがった呼び出し" $ do
    -- each place and message was checked with pcre2test 10.49
    -- 場所と文は、どれも pcre2test 10.49 で確かめた
    let wrong p place m = it (T.unpack p) $
          parsePattern [] p `shouldBe` Left (Invalid place m)
        e115 = "reference to non-existent subpattern"
        e161 = "subpattern number is too big"
    wrong "(?&nosuch)"     3 e115
    wrong "(?P>nosuch)"    4 e115
    wrong "\\g<nosuch>"    3 e115
    wrong "(?3)(a)"        3 e115
    wrong "(?1)"           3 e115
    wrong "\\g<2>"         5 e115
    wrong "(a)\\g'2'"      8 e115
    wrong "(a)\\g<-2>"     5 e115
    wrong "(a)\\g<+1>"     9 e115
    wrong "(a)(?-2)"       7 e115
    wrong "(a)(?+1)"       7 e115
    wrong "(?65535)"       7 e115
    wrong "(?65536)"       7 e161
    wrong "(?12345678901)" 13 e161
    wrong "\\g<65536>"     2 e161
    wrong "(?+65536)"      8 e161
    wrong "(a)(?-65536)"   11 e161
    -- too big is told before the missing ) or >
    -- 大きすぎることは、) や > がないことより先に言う
    wrong "(?65536"        7 e161
    wrong "(?+65536"       8 e161
    wrong "\\g<65536"      2 e161
    -- back past the first group: told at once, before what follows
    -- 最初のグループより前を指す：うしろより先に、すぐに言う
    wrong "(?-1)("         4 e115
    wrong "(?-1"           4 e115
    wrong "\\g<-1"         2 e115
    wrong "(?1)b(?-1)"     9 e115
    wrong "(a)(?-2)("      7 e115
    wrong "\\g{-1}("        2 e115
    wrong "\\g-1("          4 e115
    wrong "(?+0)"          4 "a relative value of zero is not allowed"
    wrong "\\g<-0>"        2 "a relative value of zero is not allowed"
    wrong "(?R"            3
      "(?R (recursive pattern call) must be followed by a closing\
      \ parenthesis"                                              -- 158
    wrong "(?1"            3 "missing closing parenthesis"        -- 114
    wrong "(?1x)(a)"       3 "missing closing parenthesis"
    wrong "(?&a"           4 "missing closing parenthesis"
    wrong "(?<n>a)(?&n )"  11 "missing closing parenthesis"
    wrong "(?(DEFINE)"     10 "missing closing parenthesis"
    wrong "(?&)"           3 "subpattern name expected"           -- 162
    wrong "(?P>)"          4 "subpattern name expected"
    wrong "\\g<>"          3 "subpattern name expected"
    wrong "\\g< 1 >"       3 "subpattern name expected"
    wrong "(?&1a)"         4 "subpattern name must start with a non-digit"
    wrong "\\g<1"          4
      "syntax error in subpattern number (missing terminator?)"   -- 219
    wrong "\\g<1x>"        4
      "syntax error in subpattern number (missing terminator?)"
    wrong "\\g<a-b>"       4
      "syntax error in subpattern name (missing terminator?)"     -- 142
    wrong "(?(DEFINE)(?<a>x)|y)" 3
      "DEFINE subpattern contains more than one branch"           -- 154
    -- PCRE2 can measure some calls in a lookbehind; MiniRegex not yet
    -- PCRE2 は後読みの中の呼び出しを測れることがある。MiniRegex は、まだ
    it "says not yet to a call in a lookbehind" $
      parsePattern [] "(?<=(?1))(a)"
        `shouldBe` Left (Unsupported 0 "call in lookbehind")
  -- ANCHOR_END: callerrors

  -- ANCHOR: groups
  describe "groups / グループ" $ do
    -- each answer was checked with pcre2test 10.49
    -- 答えは、どれも pcre2test 10.49 で確かめた
    -- both ways: the machine (find) and the list
    -- 両方で：機械（find）と、候補のリスト
    let finds p t answer = it (show (p, t)) $ do
          fmap groups (find (surely p) t) `shouldBe` answer
          fmap groups (find (backtracking (everywhere (surely p))) t)
            `shouldBe` answer
          fmap groups (searchFromList (surely p) t 0) `shouldBe` answer
    -- a group that took no part is Nothing
    -- 使われなかったグループは Nothing
    finds "(a)|(b)"       "b"     (Just [Nothing, Just "b"])
    finds "(a)(b)?(c)"    "ac"    (Just [Just "a", Nothing, Just "c"])
    -- the start of a group opened again, undone when that way fails
    -- (two problems of testoutput1; the ST VM must put it back)
    -- 開き直したグループの始まりを、その道が失敗したら取り消す
    -- （testoutput1 の2問。ST の VM が書き戻さなければならない）
    finds "^(a\\1?){4}$" "aaaaaa" (Just [Just "aa"])
    finds "^((\\1+)|\\d)+133X$" "111133X" (Just [Just "11", Just "11"])
    -- in a repeat, the last time
    -- くり返しの中なら、最後の回
    finds "(a|b)*c"       "abac"  (Just [Just "a"])
    finds "((a)|b)+"      "ab"    (Just [Just "b", Just "a"])
    -- a group keeps what it found, even if a later round skips it
    -- あとの回が通らなくても、前に見つけたものは残る
    finds "(?:(a)|b)*"    "ab"    (Just [Just "a"])
    finds "(?:(a)|(b))+"  "ab"    (Just [Just "a", Just "b"])
    -- the empty last round counts
    -- 最後の空回りの1回も数に入る
    finds "(a*)*"         "aab"   (Just [Just ""])
    finds "(a|)+"         "ab"    (Just [Just ""])
    -- with an upper end, the empty times count (both matchers)
    -- 上の端があれば、空の回も数える（2つのマッチャーで）
    finds "(|b){2,5}$"    "bb"    (Just [Just "b"])
    -- a group inside a group comes after it: i is 2
    -- 中のグループは外のあと。i は2番
    finds "(?<o>a(?<i>b))" "ab"   (Just [Just "ab", Just "b"])
    -- with an upper end, the empty times count too, up to the end
    -- 上の端があれば、空の回も数えて、端まで回る
    it "counts the empty times of (|b){2,5}" $
      fmap (\m -> (matchText m, groups m))
        (nonEmptyAt (surely "(|b){2,5}") "bbbx" 0)
        `shouldBe` Just ("b", [Just "b"])
    -- names and numbers, and where
    -- 名前と番号、場所
    it "takes groups by number and by name, with places" $ do
      let m = find datePattern "On 2026-11-19"
      (m >>= group 0) `shouldBe` Just "2026-11-19"
      (m >>= group 2) `shouldBe` Just "11"
      (m >>= named "day") `shouldBe` Just "19"
      (m >>= named "week") `shouldBe` Nothing
      (m >>= group 4) `shouldBe` Nothing
      (m >>= namedSpan "month") `shouldBe` Just (Span "11" 8 10)
      (find (surely "(?<o>a(?<i>b))") "ab" >>= named "i") `shouldBe` Just "b"
    -- the examples of the chapter
    -- 章の例
    it "takes the dates apart and turns them round" $ do
      take 2 (dateParts records)
        `shouldBe` [("2026", "11", "19"), ("2026", "11", "20")]
      T.lines (toDayFirst records) !! 0
        `shouldBe` "19/11/2026 Mira sold a dragon scale: 300 gold"
      fmap T.lines (toDayFirstT records)
        `shouldBe` Right (T.lines (toDayFirst records))
  -- ANCHOR_END: groups

  -- ANCHOR: backrefs
  describe "back references / 後方参照" $ do
    -- each answer was checked with pcre2test 10.49
    -- 答えは、どれも pcre2test 10.49 で確かめた
    -- both matchers: the continuations (find) and the list
    -- 2つのマッチャーの両方：継続（find）と、候補のリスト
    let finds p t answer = it (show (p, t)) $ do
          fmap matchText (find (surely p) t) `shouldBe` answer
          fmap matchText (searchFromList (surely p) t 0) `shouldBe` answer
    finds "(a)\\1"             "aa"     (Just "aa")
    finds "(a)\\1"             "ab"     Nothing
    -- a group that has found nothing makes \1 fail
    -- 何も見つけていないグループなら、\1 は失敗
    finds "(a)?\\1"            "b"      Nothing
    finds "(a)|\\1b"           "b"      Nothing
    finds "\\1(a)"             "aa"     Nothing
    finds "(a\\1)"             "aa"     Nothing
    -- inside its own repeat: the time before
    -- 自分のくり返しの中なら、前の回のもの
    finds "(a|b\\1)+"          "aba"    (Just "aba")
    -- a group can repeat itself 0 times (PCRE2 agrees with its start
    -- optimizations turned off: pcre2/nso.txt)
    -- 自分自身を0回くり返せる（PCRE2 も、最適化を切れば同じ：pcre2/nso.txt）
    finds "(bb|\\1*a)"         "\na"    (Just "a")
    -- the + of a group that refers to itself: no second round after an
    -- empty first one (the lastOfMany of repeatAtom)
    -- 自分を参照するグループの +：空の1回目のあとは回らない
    -- （repeatAtom の lastOfMany）
    finds "(?P<abn>(?P=abn)xxx|)+" "xxx"  (Just "")
    -- \10 is a reference when 10 groups have opened before it; if not,
    -- it is \010 (the backspace, \b)
    -- \10 は、その前に10のグループが開いていれば後方参照。でなければ
    -- \010（バックスペース、\b）
    finds "(a)(b)(c)(d)(e)(f)(g)(h)(i)\\10(j)" "abcdefghi\bj"
      (Just "abcdefghi\bj")
    finds "\\10(a)(b)(c)(d)(e)(f)(g)(h)(i)(j)" "\babcdefghij"
      (Just "\babcdefghij")
    finds "(a)(b)(c)(d)(e)(f)(g)(h)(i)(j\\10)" "abcdefghij\b" Nothing
    -- a name inside a group, (?: that does not count, and +1
    -- グループの中の名前、数に入らない (?:、+1
    finds "(?<o>a(?<i>b))\\k<i>" "abb"   (Just "abb")
    finds "(a)(?:b)\\g{-1}"     "aba"    (Just "aba")
    finds "(?:\\g{+1}x|(a))+"   "aax"    (Just "aax")
    -- the ways of writing it
    -- 書き方いろいろ
    finds "(?<y>[0-9]+)-\\k<y>" "12-12" (Just "12-12")
    finds "(?<x>a)\\k'x'\\k{x}\\g{x}(?P=x)\\g{1}\\g1\\g{-1}\\g-1"
                               "aaaaaaaaa" (Just "aaaaaaaaa")
    finds "(?'name'ab)\\k{ name }(?P=name)" "XabababX" (Just "ababab")
    finds "\\k<x>(?<x>a)"      "a"      Nothing
    -- \10 is a reference with ten groups, octal without
    -- \10 は、グループが10あれば後方参照、なければ8進
    finds "\\10(a)"            "\x08\&a" (Just "\x08\&a")
    finds (T.replicate 10 "(a)" <> "\\10") (T.replicate 11 "a")
                               (Just (T.replicate 11 "a"))
    finds "[\\1]"              "\x01"   (Just "\x01")
    -- a word written twice, and what \b would fix
    -- 2回書いた言葉と、\b が直すもの
    -- (since the chapter on looking around, whole words: \b)
    -- （まわりを見る章から、言葉まるごと：\b）
    it "finds the words written twice" $
      doubledWords notes `shouldBe` ["the", "near"]
  -- ANCHOR_END: backrefs

  -- ANCHOR: referrors
  describe "wrong references, like PCRE2 10.49 / まちがった参照" $ do
    -- each place and message was checked with pcre2test 10.49
    -- 場所と文は、どれも pcre2test 10.49 で確かめた
    let wrong p place m = it (T.unpack p) $
          parsePattern [] p `shouldBe` Left (Invalid place m)
        e115 = "reference to non-existent subpattern"
    wrong "(a)\\2"      5 e115
    wrong "\\8"         2 e115
    wrong "(a)\\81"     6 e115
    wrong "(a)\\g2"     6 e115
    wrong "(a)\\g{2}"   8 e115
    wrong "(a)\\g-2"    7 e115
    wrong "(a)\\g{-2}"  5 e115
    wrong "(a)\\g{0}"   8 e115
    wrong "(a)\\g{+1}"  9 e115
    wrong "(a)\\k<x>"   6 e115
    wrong "(a)\\k'x'"   6 e115
    wrong "(a)\\k{x}"   6 e115
    wrong "(a)\\g{x}"   6 e115
    wrong "(a)(?P=x)"   7 e115
    wrong "(a)\\g{-0}"  5 "a relative value of zero is not allowed"  -- 126
    wrong "(a)\\g+0"    7 "a relative value of zero is not allowed"
    wrong "(a)\\g-0"    7 "a relative value of zero is not allowed"
    wrong "\\g{+0"      2 "a relative value of zero is not allowed"
    wrong "b(?P"        4 "missing closing parenthesis"              -- 114
    wrong "(?P)"        4 "unrecognized character after (?P"         -- 141
    wrong "(?Px)"       4 "unrecognized character after (?P"
    wrong "(a)\\99999"  9 "subpattern number is too big"            -- 161
    -- 65535 is the largest group number; above it, the number is told
    -- 65535 がいちばん大きいグループの番号。超えたら、番号のことを言う
    wrong "\\g{65535}"     9 e115
    wrong "\\g{65536}"     2 "subpattern number is too big"          -- 161
    wrong "\\g65536"       7 "subpattern number is too big"
    wrong "(a)\\g{-65536}" 5 "subpattern number is too big"
    wrong "(a)\\g-65536"  11 "subpattern number is too big"
    wrong "(a)\\k<1>"   7 "subpattern name must start with a non-digit"
    wrong "(a)\\k<>"    6 "subpattern name expected"                 -- 162
    wrong "(a)\\g{}"    6 "subpattern name expected"
    wrong "(a)\\g{-a}"  6 "subpattern name expected"
    wrong "(?P=)"       4 "subpattern name expected"
    wrong "(a)\\k<x"    7
      "syntax error in subpattern name (missing terminator?)"     -- 142
    wrong "(a)\\g{1x}"  7
      "syntax error in subpattern number (missing terminator?)"   -- 219
    wrong "(a)\\g"      5
      "\\g is not followed by a braced, angle-bracketed, or quoted\
      \ name/number or by a plain number"                          -- 157
    wrong "(a)\\k"      5
      "\\k is not followed by a braced, angle-bracketed, or quoted name"
    -- \g<1> calls a group (the chapter on recursion)
    -- \g<1> はグループの呼び出し（再帰の章）
    it "reads \\g<1> as a call" $
      fmap render (parsePattern [] "(a)\\g<1>") `shouldBe` Right "(a)(?1)"
  -- ANCHOR_END: referrors

  -- ANCHOR: findall
  describe "findAll and split / 全部の一致と切れ端" $ do
    -- each answer was checked with pcre2test 10.49 (/g)
    -- 答えは、どれも pcre2test 10.49 の /g で確かめた
    let all' p t answer = it (show (p, t)) $
          map matchText (findAll (surely p) t) `shouldBe` answer
    all' "x*"   "axbxx" ["", "x", "", "xx", ""]
    all' "a??"  "a"     ["", "a", ""]
    all' "$"    "a"     [""]
    all' "a*"   "abbab" ["a", "", "", "a", "", ""]
    all' ""     "日本"  ["", "", ""]
    -- the same as Python's re.split
    -- Python の re.split と同じ
    it "splits around empty matches, too" $
      split (surely "x*") "axbxx" `shouldBe` ["", "a", "", "b", "", ""]
    -- the pieces and the matches, one after the other, make the text
    -- 切れ端と見つけたものを交互に並べると、もとの文字列
    prop "pieces and matches, put together, are the text" $
      forAll genPattern $ \p -> forAll genText $ \t ->
        case compile p of
          Left _   -> property True
          Right re -> T.concat (weave (split re t)
                        (map matchText (findAll re t))) === t
  -- ANCHOR_END: findall

  -- ANCHOR: templates
  describe "templates / テンプレート" $ do
    -- each answer was checked with pcre2test 10.49 (replace=)
    -- 答えは、どれも pcre2test 10.49 の replace= で確かめた
    let ymd = surely "(?<y>[0-9]{4})-(?<m>[0-9]{2})"
        subs tpl t answer = it (show (tpl, t)) $
          fmap (\x -> replaceTemplate ymd x t) (template ymd tpl)
            `shouldBe` Right answer
        wrong tpl place m = it (show tpl) $
          template ymd tpl `shouldBe` Left (Invalid place m)
    subs "$m.$y.$$5.$1x.${1}x" "2026-11" "11.2026.$5.2026x.2026x"
    subs "<$01x>"              "2026-11" "<2026x>"
    subs "${0}!"               "2026-11" "2026-11!"
    wrong "${dya}"  6 "unknown substring"                         -- -49
    wrong "$9"      2 "unknown substring"
    wrong "<$12>"   3 "unknown substring"
    wrong "$x"      2 "unknown substring"
    wrong "${1"     3
      "expected closing curly bracket in replacement string"      -- -58
    -- after a digit, only digits, then }
    -- 数字のあとは数字だけ。そのあとに }
    wrong "${1x}"   3
      "expected closing curly bracket in replacement string"
    wrong "${12}"   3 "unknown substring"
    wrong "$"       1 "invalid replacement string"                -- -35
    wrong "$-"      1 "invalid replacement string"
    wrong "<${}>"   3 "invalid replacement string"
    wrong "<${ 1 }>" 3 "invalid replacement string"
    -- replaceTemplate changes only the first one
    -- replaceTemplate は最初の1つだけ
    it "replaceTemplate changes only the first one" $
      fmap (\x -> replaceTemplate (surely "(a)") x "aa")
        (template (surely "(a)") "<$1>")
        `shouldBe` Right "<a>a"
    -- a Japanese name; $*MARK is not yet
    -- 日本語の名前。$*MARK は、まだ
    it "takes a Japanese name, and says not yet to $*MARK" $ do
      fmap (\x -> replaceAllTemplate (surely "(?<年>a)") x "a")
        (template (surely "(?<年>a)") "<${年}>")
        `shouldBe` Right "<a>"
      template (surely "(a)") "<$*MARK>"
        `shouldBe` Left (Unsupported 1 "$*MARK")
    -- a group that found nothing puts in nothing
    -- 何も見つけなかったグループは、何も差しこまない
    it "puts nothing in for a group that found nothing" $
      fmap (\x -> replaceAllTemplate (surely "(a)|(b)") x "ab")
        (template (surely "(a)|(b)") "<$2>")
        `shouldBe` Right "<><b>"
  -- ANCHOR_END: templates

  -- ANCHOR: unicode
  describe "Unicode and flags / Unicode とフラグ" $ do
    -- each answer was checked with pcre2test 10.49 (utf, and ucp unless
    -- Ascii)
    -- 答えは、どれも pcre2test 10.49 で確かめた（utf と、Ascii でなければ
    -- ucp）
    let cases =
          [ ("\\d+", [], "記録 ２０２６年と2026年", (Just "２０２６"))
          , ("\\d+", [Ascii], "記録 ２０２６年と2026年", (Just "2026"))
          , ("\\w+", [], "名前:ラムダ_1", (Just "名前"))
          , ("\\w+", [Ascii], "名前:ラムダ_1", (Just "_1"))
          , ("\\s+", [], "a\x3000\&\xa0\&b", (Just "\x3000\&\xa0\&"))
          , ("\\s+", [Ascii], "a\x3000\&\xa0\&\tb", (Just "\t"))
          , ("\\h+", [Ascii], "x\x3000\&\xa0\&y", (Just "\x3000\&\xa0\&"))
          , ("\\v", [], "a\x2028\&b", (Just "\x2028\&"))
          , ("\\D+", [], "２０ab", (Just "ab"))
          , ("\\W+", [], "名前 !?x", (Just " !?"))
          , ("(?a)\\d+", [], "２０２６と2026", (Just "2026"))
          , ("(?aD)\\d+\\w+", [], "２０２６と2026x", (Just "2026x"))
          , ("(*UCP)\\d+", [Ascii], "２０２６", (Just "２０２６"))
          , ("\\N+", [DotAll], "ab\ncd", (Just "ab"))
          , ("\\N{U+263a}", [], "x☺y", (Just "☺"))
          , ("[[:alpha:]]+", [], "123élan", (Just "élan"))
          , ("[[:alpha:]]+", [Ascii], "123élan", (Just "lan"))
          , ("[[:digit:][:upper:]]+", [], "abCD12x", (Just "CD12"))
          , ("[[:^digit:]]+", [], "12ab34", (Just "ab"))
          , ("[[:punct:]]+", [], "a!?、。§b", (Just "!?、。§"))
          , ("[[:punct:]]+", [], "a©¬b", Nothing)
          , ("[[:xdigit:]]+", [], "xＡ０fg", (Just "Ａ０f"))
          , ("[[:space:]]+", [], "a\x3000\&\x85\&b", (Just "\x3000\&\x85\&"))
          , ("\\p{Han}+", [], "記録室のノート", (Just "記録室"))
          , ("\\p{Hiragana}+", [], "記録室のノート", (Just "の"))
          , ("\\p{Katakana}+", [], "記録室のノート", (Just "ノート"))
          , ("\\p{sc:Katakana}+", [], "記録室のノート", (Just "ノ"))
          , ("\\p{Lu}+", [], "abCDe", (Just "CD"))
          , ("\\p{L}+", [], "123Ωmega!", (Just "Ωmega"))
          , ("\\pN+", [], "x①②3y", (Just "①②3"))
          , ("\\P{L}+", [], "ab12!c", (Just "12!"))
          , ("\\p{^L}+", [], "ab12!c", (Just "12!"))
          , ("\\p{ sc = greek }+", [], "abΩμc", (Just "Ωμ"))
          , ("[\\p{Han}\\p{Hira}]+", [], "ノート記録のx", (Just "ー"))
          , ("\\p{Any}", [DotAll], "\n", (Just "\n"))
          , ("\\p{Common}", [], "〉", (Just "〉"))
          , ("\\p{Xuc}+", [], "a$@`\xa0\&b", (Just "$@`\xa0\&"))
          , ("\\p{Qaai}\\p{qaac}", [], "a\x301\&\x2C80\&",
             (Just "\x301\&\x2C80\&"))
          , ("[[:graph:]]", [], "\x61C\&\x180E\&\x2066\&", Nothing)
          , ("[[:print:]]", [], "\x61C\&\x180E\&\x2066\&", (Just "\x180E\&"))
          , ("dragon", [Caseless], "a DRAGON", (Just "DRAGON"))
          , ("é", [Caseless], "CAFÉ", (Just "É"))
          , ("k", [Caseless], "K", (Just "K"))
          , ("K", [Caseless], "k", (Just "k"))
          , ("s", [Caseless], "ſ", (Just "ſ"))
          , ("ß", [Caseless], "ẞ", (Just "ẞ"))
          , ("ß", [Caseless], "SS", Nothing)
          , ("i", [Caseless], "İ", Nothing)
          , ("ı", [Caseless], "I", Nothing)
          , ("σ+", [Caseless], "Σςσ", (Just "Σςσ"))
          , ("[a-z]+", [Caseless], "MiniRegex", (Just "MiniRegex"))
          , ("[^k]", [Caseless], "K", Nothing)
          , ("[k-m]+", [Caseless], "KLM", (Just "KLM"))
          , ("\\p{Lu}+", [Caseless], "abC", (Just "abC"))
          , ("[[:upper:]]+", [Caseless], "abC", (Just "C"))
          , ("[[:upper:]]+", [Caseless, Ascii], "abC", (Just "abC"))
          , ("(?i)(é\n)\\1^b", [Multiline], "é\nÉ\nb", (Just "é\nÉ\nb"))
          , ("(a)\\1", [Caseless], "aA", (Just "aA"))
          , ("(\\w+) \\1", [Caseless], "Lam LAM", (Just "Lam LAM"))
          , ("(?i)lam", [], "LAM", (Just "LAM"))
          , ("a(?i)b", [], "aB", (Just "aB"))
          , ("a(?i)b", [], "AB", Nothing)
          , ("(a(?i)b|c)", [], "C", (Just "C"))
          , ("(?i:a)b", [], "AB", Nothing)
          , ("(?i:a)b", [], "Ab", (Just "Ab"))
          , ("(?i)a(?-i)b", [], "AB", Nothing)
          , ("(?i)a(?^)b", [], "Ab", (Just "Ab"))
          , ("(?a)(?^)\\d+", [], "２2", (Just "2"))
          , ("(?U)(?^)a+", [], "aaa", (Just "a"))
          , ("(?m)^b", [], "a\nb", (Just "b"))
          , ("^b", [], "a\nb", Nothing)
          , ("(?s).+", [], "a\nb", (Just "a\nb"))
          , (".+", [], "a\nb", (Just "a"))
          , ("(?s:.)\\N", [], "\nab", (Just "\na"))
          , ("(?x) a b c # comment", [], "abc", (Just "abc"))
          , ("(?x) a \\  b", [], "a b", (Just "a b"))
          , ("(?x)[ ]", [], "a b", (Just " "))
          , ("(?xx)[a b]+", [], "a b", (Just "a"))
          , ("\\d+(?#year)-\\d+", [Extended], "2026 - 11", Nothing)
          , ("(?n)(a)(?<n>b)", [], "ab", (Just "ab"))
          , ("(?U)a+", [], "aaa", (Just "a"))
          , ("(?U)a+?", [], "aaa", (Just "aaa"))
          , ("(?|(a)|(b)(c))(d)", [], "bcd", (Just "bcd"))
          , ("(?|(\\d+)年|(\\d+)/)", [], "11/19", (Just "11/"))
          , ("\\Aab", [Multiline], "x\nab", Nothing)
          , ("ab\\z", [], "ab\n", Nothing)
          , ("ab\\Z", [], "ab\n", (Just "ab"))
          , ("ab$", [], "ab\n", (Just "ab"))
          , ("[\\w-]+", [], "a-b c", (Just "a-b"))
          ]
    -- both matchers: the continuations (find) and the list
    -- 2つのマッチャーの両方：継続（find）と、候補のリスト
    mapM_ (\(p, opts, t, answer) ->
             it (show (p, opts, t)) $ do
               let re = surelyWith opts p
               fmap matchText (find re t) `shouldBe` answer
               fmap matchText (searchFromList re t 0) `shouldBe` answer)
      cases
    -- (?| ... ): the branches share numbers, and the group after it
    -- is numbered after the branch with the most groups
    -- (?| ... )：枝どうしで番号を分け合い、うしろのグループは、
    -- グループのいちばん多い枝の次の番号
    let resets p t answer = it (show (p, t)) $ do
          fmap groups (find (surely p) t) `shouldBe` answer
          fmap groups (searchFromList (surely p) t 0) `shouldBe` answer
    resets "(?|(a)|(b)(c))(d)" "bcd"
      (Just [Just "b", Just "c", Just "d"])
    resets "(?|(a)|(b)(c))(d)" "ad" (Just [Just "a", Nothing, Just "d"])
    resets "(?|(a)|(b)(c))\\g{-1}" "bcc" (Just [Just "b", Just "c"])
    resets "(?|(a)|(b)(c))\\g{-1}" "aa" Nothing
    it "counts the groups of (?| ... ) by its largest branch" $
      fmap groupCount (parsePattern [] "(?|(a)|(b)(c))(d)") `shouldBe` Right 3
    it "takes the month in three ways" $
      map monthOf ["11月19日", "2026-11-19", "11/19"]
        `shouldBe` [Just "11", Just "11", Just "11"]
    -- the few characters whose fold is not lower(upper(c))
    -- 代表が「大文字の小文字」でない、いくつかの文字
    it "folds like CaseFolding.txt" $ do
      map fold "aAK\x212Aſ\x130\x131\x1FD3\xFB06"
        `shouldBe` "aakks\x130\x131\x390\xFB05"
      caseVariants 'k' `shouldBe` "Kk\x212A"
      caseVariants '日' `shouldBe` "日"
    -- places in bytes: 名 and 前 are three bytes each in UTF-8
    -- バイトで数えた場所：名と前は、UTF-8 でそれぞれ3バイト
    it "gives places in bytes" $ do
      let t = "名前: Lam"
          m = maybe (error "no match") id (find (surely "Lam") t)
      (matchStart m, matchEnd m) `shouldBe` (4, 7)
      byteSpan t (matchSpan m) `shouldBe` (8, 11)
      byteOffset t 2 `shouldBe` 6
      -- the end in bytes, too: 前 is three bytes
      -- 終わりもバイトで：前は3バイト
      let spanOf p = fmap (byteSpan t . matchSpan) (find (surely p) t)
      spanOf "名前" `shouldBe` Just (0, 6)
      spanOf "前: L" `shouldBe` Just (3, 9)
    -- names of groups, and in templates, may be Unicode letters
    -- グループの名前とテンプレートの名前に、Unicode の文字を使える
    it "takes ${年} in a template" $ do
      let re = surely "(?<年>\\d+)年"
      fmap (\x -> replaceAllTemplate re x "2026年") (template re "<${年}>")
        `shouldBe` Right "<2026>"
      -- Ⅻ is a number, but not a decimal digit: not in a name
      -- Ⅻ は数字の仲間だが、10進の数字ではない：名前に入らない
      fmap (const ()) (template (surely "(a)") "<${Ⅻ}>")
        `shouldBe` Left (Invalid 3 "invalid replacement string")
    -- the flags are in the tree: (?i) changes the atoms after it
    -- フラグは木の中にある。(?i) は、うしろのアトムを変える
    it "writes the flags into the tree" $
      parsePattern [] "a(?i)b."
        `shouldBe` Right (Pattern (Branch
          [ Quantified (Lit 'a') once
          , Quantified (NoCase (Lit 'b')) once
          , Quantified AnyChar once ] :| []))
    -- ANCHOR: unicodeprops
    -- one character, against the real PCRE2 with Ucp: \d, \w ...
    -- 1文字ずつ、Ucp を付けた本物の PCRE2 とくらべる：\d・\w など
    prop "agrees with PCRE2 on the classes of one character" $
      forAll genUnicodeChar $ \c ->
        forAll (elements unicodeClasses) $ \p ->
          counterexample (T.unpack p) $
            isMatch (surely p) (T.singleton c)
              === Pcre2.matchesOpt Pcre2.Ucp p (T.singleton c)
    -- and the same, but for case: (?i) with one character
    -- 大文字と小文字のちがいだけ：(?i) と1文字
    prop "agrees with PCRE2 on which characters are the same but case" $
      forAll genUnicodeChar $ \c ->
        forAll (oneof [elements (caseVariants c), genUnicodeChar]) $ \d ->
          let p = charPattern c
          in  counterexample (T.unpack p) $
                isMatch (surelyWith [Caseless] p) (T.singleton d)
                  === Pcre2.matchesOpt (Pcre2.Ucp <> Pcre2.Caseless) p
                        (T.singleton d)
    -- ANCHOR_END: unicodeprops
  -- ANCHOR_END: unicode

  -- ANCHOR: unicodeerrors
  describe "wrong patterns of this chapter, like PCRE2 10.49 / まちがい" $ do
    -- each place and message was checked with pcre2test 10.49
    -- 場所と文は、どれも pcre2test 10.49 で確かめた
    let wrong p place m = it (T.unpack p) $
          parsePattern [] p `shouldBe` Left (Invalid place m)
    wrong "a(?z)b"        4 "unrecognized character after (? or (?-"  -- 111
    wrong "a(?i)*"        6
      "quantifier does not follow a repeatable item"  -- 109
    wrong "(?i"           3 "missing closing parenthesis"  -- 114
    wrong "(?i:a"         5 "missing closing parenthesis"  -- 114
    wrong "(?"            2 "missing closing parenthesis"  -- 114
    wrong "\\p{Letter}"  10 "unknown property after \\P or \\p"  -- 147
    wrong "\\p{L"         4 "malformed \\P or \\p sequence"  -- 146
    wrong "\\p"           2 "malformed \\P or \\p sequence"  -- 146
    wrong "\\px"          3 "unknown property after \\P or \\p"  -- 147
    -- PCRE2 stops at a character that cannot be in a name
    -- 名前に使えない文字のところで、PCRE2 は止まる
    wrong "\\p{|}"        4 "malformed \\P or \\p sequence"  -- 146
    wrong "^\\p{P|}"      6 "malformed \\P or \\p sequence"  -- 146
    wrong "\\P{#a"        4 "malformed \\P or \\p sequence"  -- 146
    wrong "\\N{5,2}"      2 "numbers out of order in {} quantifier"  -- 104
    wrong "[[:foo:]]"     8 "unknown POSIX class name"  -- 130
    wrong "[\\d-z]"       4 "invalid range in character class"  -- 150
    wrong "[a-\\d]"       5 "invalid range in character class"  -- 150
    wrong "[\\N]"         3 "\\N is not supported in a class"  -- 171
    wrong "[\\R]"         3
      "escape sequence is invalid in character class"  -- 107
    wrong "\\N{abc}"      3
      "PCRE2 does not support \\F, \\L, \\l, \\N{name}, \\U, or \\u"  -- 137
    wrong "(?i-m-s)a"     6 "invalid hyphen in option setting"  -- 194
    wrong "(?^-i)a"       4 "invalid hyphen in option setting"  -- 194
    wrong "\\N{U+}"       5
      "digits missing after \\x or in \\x{} or \\o{} or \\N{U+}"  -- 178
  -- ANCHOR_END: unicodeerrors

  -- ANCHOR: looking
  describe "looking around / まわりを見る" $ do
    -- each answer was checked with pcre2test 10.49 (pcre2/*.txt, and
    -- more)
    -- 答えは、どれも pcre2test 10.49 で確かめた（pcre2/*.txt など）
    -- first: both matchers, the continuations (find) and the list
    -- first：2つのマッチャーの両方。継続（find）と、候補のリスト
    let all' p t answer = it (show (p, t)) $
          map matchText (findAll (surely p) t) `shouldBe` answer
        first p t answer = it (show (p, t)) $ do
          fmap allGroups (find (surely p) t) `shouldBe` answer
          fmap allGroups (searchFromList (surely p) t 0) `shouldBe` answer
        places p t = map (\m -> (matchStart m, matchEnd m))
                         (findAll (surely p) t)
    -- \b and \B
    -- \b と \B
    all' "\\b[0-9]{4}-[0-9]{2}-[0-9]{2}\\b" "Room 1234-56-789 is closed" []
    all' "\\b([a-z]+) \\1\\b" notes ["the the", "near near"]
    all' "\\bcafé\\b" "a café." ["café"]
    all' "(?aW)\\bcafé\\b" "a café." []
    it "finds \\b and \\B where PCRE2 does" $ do
      map matchStart (findAll (surely "\\b") "ab cd") `shouldBe` [0, 2, 3, 5]
      map matchStart (findAll (surely "\\B") "ab cd") `shouldBe` [1, 4]
    -- lookahead
    -- 先読み
    all' "\\d+(?= gold)" "for 300 gold, a herb for 5 silver" ["300"]
    all' "\\d+(?! gold)" "300 gold, 5 silver" ["30", "5"]
    first "\\d+(?=(gold))" "300gold" (Just ("300" :| ["gold"]))
    first "(?!(a))b\\1?" "b" (Just ("b" :| [""]))
    first "(?=(a))a\\1?" "aa" (Just ("aa" :| ["a"]))
    -- a look with no upper end goes round once more than it must, at
    -- most (PCRE2 reads {n,} on a look as {n,n+1}): both matchers
    -- 上の端のない「見る」ものは、「必ず」より多くても1回だけ回る（PCRE2 は
    -- 見るものの {n,} を {n,n+1} と読む）。2つのマッチャーの両方で
    let both p t answer = it (show (p, t)) $ do
          fmap allGroups (find (surely p) t) `shouldBe` answer
          fmap allGroups (searchFromList (surely p) t 0) `shouldBe` answer
    both "^(?=(\\1b|a))+\\1$" "ab" (Just ("ab" :| ["ab"]))
    both "(?=(\\1b|a)){2,}" "abb" (Just ("" :| ["abb"]))
    both "(?=(a))+b" "ab" Nothing
    -- what the chapter tells, kept as examples (each answer checked
    -- with pcre2test 10.49)
    -- 章が話すことを、例として固めておく（答えは pcre2test 10.49 で確かめた）
    first "(?<=ab?)c" "axc" Nothing                -- ends just here
    first "(?<=(a|aa))b" "aab" (Just ("b" :| ["aa"]))  -- farthest first
    first "a(?!b)" "ab" Nothing
    it "puts a\\K| where PCRE2 does (the night's counterexample)" $
      places "a\\K|" "aaba" `shouldBe` [(1, 1), (2, 2), (4, 4)]
    it "finds every newline with \\R" $
      length (findAll (surely "\\R") "a\vb\fc\x2028\&d\x2029\&e\x85\&f")
        `shouldBe` 5
    -- the chapter's other GHCi examples, kept as examples
    -- 章のほかの GHCi の例も、例として固めておく
    all' "\\Bx\\B" "axb x" ["x"]
    all' "(?<!price:)\\b\\d+" "price:12 34" ["34"]
    all' "(?<=-)\\d+" "1-2-3" ["2", "3"]  -- a lookbehind can look back
    all' "\\d+-\\K\\d+" "1-2-3" ["2"]           -- \\K's front is eaten
    all' "\\d+(?!\\d| gold)" "300 gold 5" ["5"]
    all' "(?<=a)b|a(?=b)" "ab" ["a", "b"]
    all' "x\\K\\d" "x1 x2 3" ["1", "2"]
    it "does not give back what (?>a*) took" $
      isMatch (surely "(?>a*)a") "aaa" `shouldBe` False
    it "reads \\B with (?aW) as ASCII" $ do
      map fst (places "(?aW)\\B" "é") `shouldBe` [0, 1]
      places "\\B" "é" `shouldBe` []
    it "checks a word for the vault" $
      map goodPassword ["Lambda2026", "lambda2026", "Lambda-dragon-7", "L2a"]
        `shouldBe` [True, False, False, False]
    -- lookbehind, with a length that can change
    -- 後読み。長さが変わってもよい
    all' "(?<=price:\\s?)\\d+" "price:1200 gold, price: 80 gold, price:   7"
      ["1200", "80"]
    all' "(?<=colour|color)s" "colors colours" ["s", "s"]
    first "(?<=(a|aa))b" "aab" (Just ("b" :| ["aa"]))
    first "(?<=a|(aa))b" "aab" (Just ("b" :| [""]))
    first "(?<=(a{1,3}?))b" "aaab" (Just ("b" :| ["aaa"]))
    all' "(?<=^|,)\\w+" "a,bb,c" ["a", "bb", "c"]
    all' "(?<=(?<=a)b)c" "abc xbc" ["c"]
    all' "(?<=x(?=y))y" "xy" ["y"]
    all' "(?<=\\R)x" "a\r\nx" ["x"]
    -- atomic groups and possessive quantifiers
    -- アトミックグループと所有的な量指定子
    all' "(?>a|ab)c" "abc" []
    all' "(?:a|ab)c" "abc" ["abc"]
    all' "a*+a" "aaa" []
    all' "a++b" "aaab" ["aaab"]
    all' "(?>a+)b" "aaab" ["aaab"]
    it "lists one end for (?>a+)+ and (a++)+" $ do
      endsAtStart "(?>a+)+" "aaaaaac" `shouldBe` 1
      endsAtStart "(a++)+" "aaaaaac" `shouldBe` 1
      endsAtStart "(a+)+" "aaaaaac" `shouldBe` 63
    -- \K
    all' "price:\\s*\\K\\d+" "price:1200 gold, price:   7 gold" ["1200", "7"]
    first "(price):\\K\\d+" "price:1200" (Just ("1200" :| ["price"]))
    it "finds a\\K where PCRE2 does" $ do
      map (\m -> (matchStart m, matchEnd m)) (findAll (surely "a\\K") "aaa")
        `shouldBe` [(1, 1), (2, 2), (3, 3)]
      map matchStart (findAll (surely "(?=a)\\K") "aa") `shouldBe` [0, 1]
      replaceAll (surely "a\\Kb") "-" "abab" `shouldBe` "a-a-"
    -- \R
    it "splits at any newline with \\R" $
      linesR windowsNote `shouldBe` ["Mira", "Ruby", "Lam", "GHC"]
    all' "\\R\\n" "\r\n" []
    all' "(?:\r\n|\n|\r)\n" "\r\n" ["\r\n"]
    -- the examples of the chapter
    -- 章の例
    it "finds the prices of the ledger" $ do
      goldAmounts ledger `shouldBe` ["300", "1200", "80", "7", "1500000"]
      prices ledger `shouldBe` ["1200", "80"]
      pricesK ledger `shouldBe` ["1200", "80", "7"]
      map commas ["7", "300", "1200", "1500000"]
        `shouldBe` ["7", "300", "1,200", "1,500,000"]
    it "leaves the room number alone" $ do
      findDates records
        `shouldBe` Right ["2026-11-19", "2026-11-20", "2026-11-21"]
      doubledWords notes `shouldBe` ["the", "near"]
      drop 3 (T.lines (toDayFirst records))
        `shouldBe` ["Room 1234-56-789 is closed"]
  -- ANCHOR_END: looking

  -- ANCHOR: lookerrors
  describe "wrong looks, like PCRE2 10.49 / まちがった「見る」もの" $ do
    -- each place and message was checked with pcre2test 10.49
    -- 場所と文は、どれも pcre2test 10.49 で確かめた
    let wrong p place m = it (T.unpack p) $
          parsePattern [] p `shouldBe` Left (Invalid place m)
        unlimited = "length of lookbehind assertion is not limited"  -- 125
        tooLong =
          "branch too long in variable-length lookbehind assertion"  -- 200
        bsk = "\\K is not allowed in lookarounds"
                <> " (but see PCRE2_EXTRA_ALLOW_LOOKAROUND_BSK)"  -- 199
    wrong "x(?<=a+)b"              1 unlimited
    wrong "(?<=price:\\s*)\\d+"     0 unlimited
    wrong "(?<=a|b+)"              0 unlimited
    wrong "(?<=a{1,300}|b+)"       0 unlimited
    wrong "x(?<=x(?<=a+))"         6 unlimited
    wrong "xy(?<=a{1,300})b"       2 tooLong
    wrong "(?<=b{1,300})(?<=a+)"   0 tooLong
    -- with a branch whose length changes, a fixed branch too must be
    -- up to 255
    -- 長さが変わる枝があれば、決まった長さの枝も 255 文字まで
    wrong "(?<=a{256}|b?)c"        0 tooLong
    -- (?:)* has no upper end, even taking nothing; a look's * is {0,1}
    -- (?:)* は、何も食べなくても上の端がない。「見る」ものの * は {0,1}
    wrong "(?<=(?:)*b)c"           0 unlimited
    wrong "(?<=()*b)c"             0 unlimited
    wrong "(?=(?>a\\K))"           11 bsk
    wrong "xy(?<=a{65535}b)b"      2
      "lookbehind assertion is too long"  -- 187
    wrong "xyz(?<=\\Ka)bcdefg"    17 bsk
    wrong "xyz(?!a\\K)bcdefg"     16 bsk
    wrong "(?<=a+)\\K(?=\\K)"       0 unlimited
    wrong "(?<=a+)("               8 "missing closing parenthesis"  -- 114
    wrong "x\\b*"                  4
      "quantifier does not follow a repeatable item"  -- 109
    wrong "x\\K+y"                 4
      "quantifier does not follow a repeatable item"  -- 109
    -- PCRE2 takes some back references in a lookbehind; MiniRegex not yet
    -- PCRE2 は、後読みの中の後方参照を受け取ることがある。MiniRegex は、まだ
    -- all fixed: up to 65535, even when the lengths differ
    -- 全部が決まった長さなら 65535 文字まで（長さがちがっても）
    it "takes (?=a)* in a lookbehind (a look's * is {0,1})" $
      fmap matchText (find (surely "(?<=(?=a)*b)c") "bc") `shouldBe` Just "c"
    it "takes long fixed branches when no branch changes" $ do
      fmap matchText (find (surely "(?<=a{256}|b)c") "bc") `shouldBe` Just "c"
      isMatch (surely "(?<=a{256})c") "c" `shouldBe` False
    it "says not yet to a back reference in a lookbehind" $ do
      parsePattern [] "(?<=(a)\\1)b"
        `shouldBe` Left (Unsupported 0 "back reference in lookbehind")
      -- with (?i), and inside a look inside the lookbehind, too
      -- (?i) のもとでも、後読みの中の「見る」ものの中でも
      parsePattern [] "(?<=(a)(?i)\\1)b"
        `shouldBe` Left (Unsupported 0 "back reference in lookbehind")
      parsePattern [] "(?<=(?=(a)\\1)aa)b"
        `shouldBe` Left (Unsupported 0 "back reference in lookbehind")
    -- an atomic group is as long as its inside
    -- アトミックグループの長さは、中の長さ
    it "measures an atomic group in a lookbehind" $
      fmap matchText (find (surely "(?<=(?>ab))c") "abc") `shouldBe` Just "c"
  -- ANCHOR_END: lookerrors

  -- ANCHOR: pcre2
  describe "the real PCRE2 / 本物の PCRE2" $ do
    -- when MiniRegex can run a pattern, it finds the first match that
    -- PCRE2 finds, at the same place (replacing it shows where it is)
    -- MiniRegex が動かせるパターンなら、PCRE2 と同じ最初の一致を、同じ
    -- 場所に見つける（置き換えてみると、場所もわかる）
    prop "finds the first match PCRE2 finds" $
      forAll genPattern $ \p -> forAll genText $ \t ->
        case compile p of
          Left _   -> label "not yet" True
          Right re -> label "compared" $
            fmap matchText (find re t) === Pcre2.match p t
              .&&. replace re "<>" t === Pcre2.sub p "<>" t
    -- and all the matches, through PCRE2's own global replace (the
    -- library's own way of finding them all steps into the middle of
    -- 日 after an empty match, but pcre2_substitute does it right)
    -- 全部の一致も、PCRE2 自身の「全部を置き換える」を通して
    -- くらべる（ライブラリの「全部を探す」は、空の一致のあと、日の
    -- 途中のバイトへ進んでしまうが、pcre2_substitute は正しく進む）
    prop "finds all the matches PCRE2 finds" $
      forAll genPattern $ \p -> forAll genText $ \t ->
        case compile p of
          Left _   -> label "not yet" True
          Right re -> label "compared" $
            replaceWith re (\m -> "<" <> matchText m <> ">") t
              === Pcre2.gsub p "<$0>" t
    -- random trees, too, with the flags m and s; the groups, too
    -- でたらめな木でも。フラグ m と s も。グループもくらべる
    -- (the library writes a group that found nothing as "")
    -- （ライブラリは、何も見つけなかったグループを "" と書く）
    prop "finds what PCRE2 finds, groups too, on random trees" $
      forAll genTreeForPcre2 $ \tr ->
        forAll (resize 12 genUnicodeLines) $ \t ->
          forAll (sublistOf [Multiline, DotAll, Caseless]) $ \opts ->
            let p = render tr
            in  counterexample (T.unpack p) $ case compileWith opts p of
                  -- PCRE2 10.47 (in the library) misses σ and K in
                  -- (?i)[$-日]; 10.49 (pcre2test) finds them, as MiniRegex
                  -- ライブラリの中の PCRE2 10.47 は (?i)[$-日] で σ や K を
                  -- 見落とす。10.49（pcre2test）は、MiniRegex と同じく
                  -- 見つける
                  _ | wideRangeNoCase opts tr -> label "PCRE2 10.47 bug" True
                  Left e   -> counterexample (show e) False
                  Right re ->
                    agreeWithin (fmap allGroups (find re t))
                      (Pcre2.capturesOpt (pcre2Exact opts) p t)
    -- the templates, against pcre2_substitute (with unset groups as "")
    -- テンプレートも、pcre2_substitute とくらべる（何も見つけなかった
    -- グループは ""）
    prop "replaces what PCRE2 replaces, with a template" $
      forAll genTreeForPcre2 $ \tr ->
        forAll (genTemplate (groupCount tr)) $ \tpl ->
        forAll (resize 12 genAscii) $ \t ->
          let p = render tr
          in  counterexample (T.unpack p) $
              case (compile p, template (surely p) tpl) of
                (Right re, Right x) ->
                  agreeWithin (replaceAllTemplate re x t)
                    (Pcre2.subOpt
                      (pcre2Exact []
                        <> Pcre2.SubGlobal <> Pcre2.SubUnsetEmpty)
                      p tpl t)
                other -> counterexample (show other) False
    -- often enough, it compares (not only "not yet")
    -- 「まだ」ばかりでなく、ちゃんとくらべている
    prop "compares often enough" $
      checkCoverage $ forAll genPattern $ \p ->
        cover 70 (either (const False) (const True) (compile p))
          "compared" True
    -- an escaped text is found as it is, by both
    -- escape した文字列は、どちらでも、そのまま見つかる
    prop "escape finds the text as it is (answer of step 3)" $
      \s -> let t = T.pack s
            in  fmap matchText (find (surely (escape t)) t) === Just t
                  .&&. take 1 (Pcre2.match (escape t) t) === [t]
  -- ANCHOR_END: pcre2

  -- ANCHOR: parser
  describe "the parser / パーサー" $ do
    -- the date pattern of the design chapter
    -- 設計の章の、日付のパターン
    it "reads [0-9]{4}" $
      parsePattern [] "[0-9]{4}" `shouldBe` Right (Pattern (Branch
        [ Quantified (Class (CharClass False (Range '0' '9' :| [])))
                     (Quantifier (Count 4 (Just 0)) Greedy) ] :| []))
    -- the trees written by hand in the design chapter's training
    -- 設計の章のトレーニングで、手で書いた木
    it "reads the trees of the design chapter's training" $ do
      parsePattern [] "colou?r" `shouldBe` Right colourTree
      parsePattern [] "(?:ab)+|c" `shouldBe` Right choiceTree
    -- a { that is not a quantifier is the character {
    -- 量指定子でない { は、文字の {
    it "reads a { that is not a quantifier as itself" $ do
      fmap render (parsePattern [] "x{a}") `shouldBe` Right "x\\{a}"
      fmap render (parsePattern [] "a{,}") `shouldBe` Right "a\\{,}"
      fmap render (parsePattern [] "a{ 2 , 3 }") `shouldBe` Right "a{2,3}"
      fmap render (parsePattern [] "a{,3}") `shouldBe` Right "a{0,3}"
    -- lazy and possessive
    -- 控えめと、所有的
    it "reads ? and + after a quantifier" $
      fmap render (parsePattern [] "a*?b++c{1}?")
        `shouldBe` Right "a*?b++c{1}?"
    -- \Q...\E, comments, and escapes for one character
    -- \Q...\E、コメント、1文字を表す \
    it "reads \\Q...\\E, comments and escapes" $ do
      fmap render (parsePattern [] "a\\Q.*\\E+") `shouldBe` Right "a\\.\\*+"
      fmap render (parsePattern [] "a(?#note)*") `shouldBe` Right "a*"
      parsePattern [] "\\x41\\x{263a}\\o{101}\\t\\cA"
        `shouldBe` Right (literal "A\x263a\&A\t\SOH")
    -- named groups, the three ways of writing them
    -- 名前のグループ。3つの書き方
    it "reads named groups" $
      fmap render (parsePattern [] "(?<y>a)(?'m'b)(?P<d>c)")
        `shouldBe` Right "(?<y>a)(?<m>b)(?<d>c)"
    -- what the tree has no place for yet
    -- 木に、まだ居場所のないもの
    it "says not yet to what is for later chapters" $ do
      parsePattern [] "a\\G" `shouldBe` Left (Unsupported 1 "\\G")
      parsePattern [] "x(?(1)y)" `shouldBe` Left (Unsupported 1 "(?(")
      parsePattern [] "(?1(1))(a)" `shouldBe` Left (Unsupported 3 "(?n(")
      parsePattern [] "(?J)a" `shouldBe` Left (Unsupported 0 "(?J)")
      parsePattern [] "(?<*a)b" `shouldBe` Left (Unsupported 0 "(?<*")
    -- what looks like a POSIX class but is not one, and \ca
    -- POSIX の名前に見えて、そうではないもの。\ca
    it "reads look-alikes of POSIX classes, and \\ca" $ do
      parsePattern [] "[:a:b]" `shouldBe` parsePattern [] "[\\:a:b]"
      parsePattern [] "[^:alpha:]"
        `shouldSatisfy` either (const False) (const True)
      parsePattern [] "\\ca" `shouldBe` parsePattern [] "\\cA"
    -- render puts a \ before a : at the head of a set ([\:-b:])
    -- render は、集まりの頭の : に \ を付ける（[\:-b:]）
    it "writes [\\:-b:], not [:-b:]" $
      fmap render (parsePattern [] "[\\:-b:]") `shouldBe` Right "[\\:-b:]"
    -- a comment or a lone \\E between a quantifier and its ? or +
    -- 量指定子と ?・+ のあいだのコメントや、ひとりの \\E
    it "reads past a comment before ? and +" $ do
      parsePattern [] "a*(?#x)?" `shouldBe` parsePattern [] "a*?"
      -- ANCHOR: lonee
      -- (a lone \E there is not yet: PCRE2 10.47 and 10.49 differ)
      -- （ひとりの \E は、まだ。PCRE2 の 10.47 と 10.49 でちがう）
      parsePattern [] "a*\\E?"
        `shouldBe` Left (Unsupported 2 "\\E after a quantifier")
      -- ANCHOR_END: lonee
      parsePattern [] "a*\\Q\\E?" `shouldBe` parsePattern [] "a*?"
      parsePattern [] "a*(?#x)+" `shouldBe` parsePattern [] "a*+"
    -- the ^ is under the line of the trouble; a tab is 8 columns, and
    -- 名 and 前 are 2 each
    -- ^ は、つまずいた行の下。タブは8桁ごと、名と前は2桁ずつ
    -- under (?xx), spaces before the ^ of a class do not hide it
    -- (?xx) のもとでは、文字の集まりの ^ の前の空白が ^ を隠さない
    it "reads [ ^a] under (?xx) as [^a]" $ do
      isMatch (surely "(?xx)[ ^a]") "a" `shouldBe` False
      isMatch (surely "(?xx)[ ^a]") "b" `shouldBe` True
      isMatch (surely "(?xx)[\t^a]") "a" `shouldBe` False
    -- render puts back aT after (?-aP) when it is still needed
    -- render は、(?-aP) のあと、まだ要る aT を付け直す
    it "keeps aT when render takes aP away" $ do
      let p = "(?aP)[[:alpha:]](?-aP)(?aT)[[:alpha:][:digit:]]"
      fmap render (parsePattern [] p) `shouldBe` Right p
      isMatch (surely p) "a\xff11" `shouldBe` False
      isMatch (surely p) "a1" `shouldBe` True
    it "points under the right line and column" $ do
      explain "a\n[z-a]" (Invalid 6 "x")
        `shouldBe` "a\n[z-a]\n    ^\nwrong pattern at 6: x\n"
      explain "\ta{5,2}" (Invalid 6 "x")
        `shouldBe` "\ta{5,2}\n             ^\nwrong pattern at 6: x\n"
      explain "名前(" (Invalid 3 "x")
        `shouldBe` "名前(\n     ^\nwrong pattern at 3: x\n"
  -- ANCHOR_END: parser

  -- ANCHOR: errors
  describe "wrong patterns, like PCRE2 10.49 / まちがい" $ do
    -- each place and message was checked with pcre2test 10.49
    -- 場所と文は、どれも pcre2test 10.49 で確かめた
    let wrong p place m = it (T.unpack p) $
          parsePattern [] p `shouldBe` Left (Invalid place m)
        e104 = "numbers out of order in {} quantifier"
        e105 = "number too big in {} quantifier"
        e106 = "missing terminating ] for character class"
        e108 = "range out of order in character class"
        e109 = "quantifier does not follow a repeatable item"
    wrong "ab\\"    3  "\\ at end of pattern"                      -- 101
    wrong "\\y"     2  "unrecognized character follows \\"         -- 103
    wrong "a{5,2}"   5  e104
    wrong "a{ 5 , 2 }" 8 e104
    wrong "{5,2}"    4  e104
    wrong "a{70000}" 7  e105
    wrong "[abc"     4  e106
    wrong "[]"       2  e106
    wrong "[z-a]"    4  e108
    wrong "*a"       1  e109
    wrong "a**"      3  e109
    wrong "a**?"     3  e109
    wrong "^*"       2  e109
    wrong "a|*b"     3  e109
    wrong "a{2}{3}"  7  e109
    wrong "(?#c)*"   6  e109
    wrong "(ab"      3  "missing closing parenthesis"              -- 114
    wrong "(?#abc"   6  "missing ) after (?# comment"              -- 118
    wrong "a)b)"     2  "unmatched closing parenthesis"            -- 122
    wrong "\\x{110000}" 9
      "character code point value in \\x{} or \\o{} is too large" -- 134
    wrong "(?<name"  7
      "syntax error in subpattern name (missing terminator?)"     -- 142
    wrong "(?<n>a)(?<n>b)" 12
      "two named subpatterns have the same name (PCRE2_DUPNAMES not set)"
    wrong "(?<1a>x)" 4  "subpattern name must start with a non-digit"
    wrong "(?<>x)"   3  "subpattern name expected"                 -- 162
    wrong "\\x{4g}"  5
      "non-hex character in \\x{} (closing brace missing?)"         -- 167
    wrong "\\x{d800}" 7
      "disallowed Unicode code point (>= 0xd800 && <= 0xdfff)"    -- 173
    wrong "\\x{"     3
      "digits missing after \\x or in \\x{} or \\o{} or \\N{U+}"  -- 178
    wrong "\\xg"     2
      "digits missing after \\x or in \\x{} or \\o{} or \\N{U+}"  -- 178
    -- a number too big (or a surrogate) is told before a wrong digit
    -- or a missing }
    -- 番号の大きすぎ（とサロゲート）は、まちがった数字や } のなさより先
    wrong "\\x{123456g}" 9
      "character code point value in \\x{} or \\o{} is too large" -- 134
    wrong "\\x{110000" 9
      "character code point value in \\x{} or \\o{} is too large" -- 134
    wrong "\\x{d800g}" 7
      "disallowed Unicode code point (>= 0xd800 && <= 0xdfff)"    -- 173
    -- the other kinds the parser says, checked with pcre2test 10.49
    -- パーサーが言う、ほかの種類（pcre2test 10.49 で確かめた）
    wrong "\\c"      2  "\\c at end of pattern"                    -- 102
    wrong "[:alpha:]" 9
      "POSIX named classes are supported only within a class"     -- 112
    wrong "[.a.]"    5  "POSIX collating elements are not supported" -- 113
    wrong "\\L"      2
      "PCRE2 does not support \\F, \\L, \\l, \\N{name}, \\U, or \\u"   -- 137
    wrong ("(?<" <> T.replicate 129 "a" <> ">x)") 132
      "subpattern name is too long (maximum 128 code units)"      -- 148
    wrong "\\o"      2  "missing opening brace after \\o"         -- 155
    wrong "\\o{8}"   4
      "non-octal character in \\o{} (closing brace missing?)"      -- 164
    wrong "\\c\x01"  3
      "\\c must be followed by a printable ASCII character"         -- 168
    wrong "(?<a-b>x)" 4
      "syntax error in subpattern name (missing terminator?)"     -- 142
  -- ANCHOR_END: errors

  -- ANCHOR: roundtrip
  describe "writing back / 書き戻す" $ do
    -- write a tree back, read it again: the same tree
    -- 木を書き戻して、読み直すと、同じ木
    prop "reads back what render wrote" $
      forAll (genTreeRefs [Greedy, Lazy, Possessive] 2) $ \tr ->
        parsePattern [] (render tr) === Right tr
    -- and named groups
    -- 名前のグループも
    it "writes back named groups" $ do
      let tree = parsePattern [] "(?<year>[0-9]{4})-(?<m>..)"
      (tree >>= parsePattern [] . render) `shouldBe` tree
  -- ANCHOR_END: roundtrip

  -- ANCHOR: pcre2errors
  describe "wrong patterns, against the real PCRE2 / 本物とくらべる" $ do
    -- when MiniRegex says "wrong", PCRE2 refuses it with the same
    -- words; when MiniRegex reads it, PCRE2 takes it
    -- MiniRegex が「まちがい」と言えば、PCRE2 も同じ文で断る。
    -- MiniRegex が読めたら、PCRE2 も受け取る
    prop "agrees with PCRE2 on what is wrong" $
      forAll genWild $ \p -> ioProperty $ do
        answer <- pcre2Error p
        pure $ case parsePattern [] p of
          Left (Unsupported _ _) -> label "not yet" True
          Left (Invalid _ m)     -> label "wrong" (answer === Just m)
          Left (NotLinear _)     -> counterexample "not reached" False
          Right _                -> label "read" (answer === Nothing)
  -- ANCHOR_END: pcre2errors

  -- ANCHOR: regexbase
  describe "the face of regex-base / regex-base の顔" $ do
    let line = "2026-11-21 Mira sold 300 gold, Ruby sold 25 gold" :: Text
        gold = "(\\w+) sold (\\d+)" :: String
    -- one operator, an answer for each type
    -- 演算子は1つ、答えは型ごとに
    it "gives the answer the type asks for" $ do
      (line RB.=~ gold :: Bool) `shouldBe` True
      (line RB.=~ gold :: Int) `shouldBe` 2
      (line RB.=~ gold :: Text) `shouldBe` "Mira sold 300"
      (line RB.=~ gold :: (Int, Int)) `shouldBe` (11, 13)
      (line RB.=~ gold :: (Text, Text, Text, [Text]))
        `shouldBe` ( "2026-11-21 ", "Mira sold 300"
                   , " gold, Ruby sold 25 gold", ["Mira", "300"] )
      (line RB.=~ gold :: [[Text]])
        `shouldBe` [ ["Mira sold 300", "Mira", "300"]
                   , ["Ruby sold 25", "Ruby", "25"] ]
      RB.getAllTextMatches (line RB.=~ gold) `shouldBe`
        (["Mira sold 300", "Ruby sold 25"] :: [Text])
    -- with no match: the empty answers
    -- 見つからなければ、空の答え
    it "gives the empty answers when nothing is found" $ do
      (line RB.=~ ("dragon" :: String) :: Text) `shouldBe` ""
      (line RB.=~ ("dragon" :: String) :: (Int, Int)) `shouldBe` (-1, 0)
      (line RB.=~~ ("dragon" :: String) :: Maybe Text) `shouldBe` Nothing
    -- places are characters, as in MiniRegex
    -- 場所は文字で数える。MiniRegex と同じ
    it "counts the places in characters" $ do
      let magic = "魔法の 300 gold" :: Text
      (magic RB.=~ ("[0-9]+" :: String) :: (Int, Int))
        `shouldBe` (4, 3)
      (magic RB.=~ ("[0-9]+" :: String) :: (Text, Text, Text))
        `shouldBe` ("魔法の ", "300", " gold")
    -- a group that took no part is (-1, 0)
    -- 使われなかったグループは (-1, 0)
    it "marks a group that took no part" $
      fmap elems (RB.matchOnce (RB.makeRegex ("(a)|(b)" :: String) :: Regex)
                    ("b" :: Text))
        `shouldBe` Just [(0, 1), (-1, 0), (0, 1)]
    -- a String works the same as a Text
    -- String でも Text と同じ
    prop "gives the same with a String" $
      forAll (elements ["\\d+", "(\\w+) sold", "o", "(?i)RUBY", "x*"]) $ \p ->
        (T.unpack line RB.=~ (p :: String) :: [[String]])
          === map (map T.unpack) (line RB.=~ p :: [[Text]])
    -- the same matches as findAll
    -- findAll と同じ一致
    prop "finds what findAll finds" $
      forAll genPattern $ \p -> forAll genText $ \t ->
        case compile p of
          Left _   -> discard
          Right re ->
            map (\a -> a ! 0) (RB.matchAll re t)
              === [ (matchStart m, matchEnd m - matchStart m)
                  | m <- findAll re t ]
    -- a wrong pattern: an error for =~, a fail for =~~
    -- まちがったパターン：=~ なら error、=~~ なら fail
    it "tells a wrong pattern" $ do
      (line RB.=~~ ("[" :: String) :: Maybe Bool) `shouldBe` Nothing
      r <- try (evaluate (line RB.=~ ("[" :: String) :: Bool))
      either (\e -> show (e :: SomeException)) show r
        `shouldContain` "missing terminating ] for character class"
    -- the flags and the limit go in through the options
    -- フラグとステップ数の上限は、設定から入れる
    it "takes the flags and the limit from the options" $ do
      let caseless = RB.makeRegexOpts (RB.CompOption [Caseless])
                       RB.defaultExecOpt ("ruby" :: String) :: Regex
      RB.matchTest caseless line `shouldBe` True
      let tight = RB.setExecOpts (RB.ExecOption 100)
                    (RB.makeRegex ("^(\\w+\\s?)+$" :: String) :: Regex)
      RB.getExecOpts tight `shouldBe` RB.ExecOption 100
      r <- try (evaluate (RB.matchTest tight (fieldOf 5)))
      r `shouldBe` Left (GaveUp 100)
      let made = RB.makeRegexOpts RB.defaultCompOpt (RB.ExecOption 100)
                   ("^(\\w+\\s?)+$" :: String) :: Regex
      RB.getExecOpts made `shouldBe` RB.ExecOption 100
      r2 <- try (evaluate (RB.matchTest made (fieldOf 5)))
      r2 `shouldBe` Left (GaveUp 100)
    -- the limit holds on every road: all the matches, the race, and
    -- the search for a non-empty match after an empty one
    -- 上限は、どの道でも効く：全部の一致、競走、空の一致のあとの探しもの
    it "keeps the limit on every road" $ do
      let tight = RB.setExecOpts (RB.ExecOption 100)
                    (RB.makeRegex ("^(\\w+\\s?)+$" :: String) :: Regex)
          givesUp :: a -> IO ()
          givesUp x = do
            r <- try (evaluate x)
            either (`shouldBe` GaveUp 100)
                   (const (expectationFailure "it did not give up")) r
      givesUp (RB.matchCount tight (fieldOf 5))
      givesUp (length (RB.matchAll tight (fieldOf 5)))
      givesUp (length (findAll tight (fieldOf 5)))
      givesUp (nonEmptyAt tight (fieldOf 5) 0 == Nothing)
      -- an empty match first, then a run with a back reference
      -- はじめに空の一致、そのあと後方参照のある探しもの
      let backRef = RB.setExecOpts (RB.ExecOption 100)
                      (RB.makeRegex ("x*|^(a+)+\\1?$" :: String) :: Regex)
      givesUp (length (findAll backRef (T.replicate 20 "a" <> "!")))
      raced <- try (findRacing tight (fieldOf 5))
      fmap (const ()) raced `shouldBe` Left (GaveUp 100)
    -- the texts come from the matches: the same as cutting the text
    -- 文字列は一致から取る。もとの文字列を切ったものと同じ
    prop "gives the texts that cutting gives" $
      forAll genPattern $ \p -> forAll genText $ \t ->
        case compile p of
          Left _   -> discard
          Right re ->
            let s = T.unpack t
            in  map (fmap fst) (RB.matchAllText re t)
                  === map (fmap (`RB.extract` t)) (RB.matchAll re t)
                .&&. map (fmap fst) (RB.matchAllText re s)
                  === map (fmap (`RB.extract` s)) (RB.matchAll re s)
                .&&. map (fmap snd) (RB.matchAllText re t)
                  === RB.matchAll re t
                .&&. map (fmap snd) (RB.matchAllText re s)
                  === RB.matchAll re s
    -- the answers of the GHCi, with a String
    -- GHCi の答えを、String で
    it "gives the same answers with a String" $ do
      let s = T.unpack line
          price = "[0-9]+ gold" :: String
      (s RB.=~ price :: Int) `shouldBe` 2
      (s RB.=~ price :: (Int, Int)) `shouldBe` (21, 8)
      (s RB.=~~ price :: Maybe String) `shouldBe` Just "300 gold"
      (s RB.=~~ ("dragon" :: String) :: Maybe String) `shouldBe` Nothing
      fmap elems (RB.matchOnce (RB.makeRegex price :: Regex) s)
        `shouldBe` Just [(21, 8)]
      let caseless = RB.makeRegexOpts (RB.CompOption [Caseless])
                       RB.defaultExecOpt ("ruby" :: String) :: Regex
      RB.matchTest caseless s `shouldBe` True
      fmap (`RB.matchTest` s)
        (RB.makeRegexOptsM (RB.CompOption [Caseless]) RB.defaultExecOpt
           ("ruby" :: String) :: Maybe Regex)
        `shouldBe` Just True
    -- many matches in a long text: no cutting from its start each time
    -- 長い文字列に一致がたくさん：一致のたびに頭から切り直さない
    it "gives the texts of many matches in linear time" $ do
      let s       = concat (replicate 200000 "あa")
          re      = RB.makeRegex ("a" :: String) :: Regex
          matched = sum [length (fst (a ! 0)) | a <- RB.matchAllText re s]
      done <- timeout 5000000 (evaluate matched)
      done `shouldBe` Just 200000
  -- ANCHOR_END: regexbase

  -- ANCHOR: neighbor
  describe "the jobs from the next town / 隣町の仕事" $ do
    -- only the import is changed: the same answers
    -- import だけを変えた。答えは同じ
    prop "gives the same answers with MiniRegex" $
      forAll (elements (T.lines (guildBook 50))) $ \l ->
        let line = T.unpack l
        in  NeighborMini.hasGold line === Neighbor.hasGold line
              .&&. NeighborMini.datesOf line === Neighbor.datesOf line
              .&&. NeighborMini.firstSale line === Neighbor.firstSale line
    it "finds the first sale" $
      NeighborMini.firstSale "2026-11-21 Mira sold 300 gold"
        `shouldBe` ("2026-11-21 ", "Mira sold 300", " gold", ["Mira", "300"])
  -- ANCHOR_END: neighbor

  -- ANCHOR: portable
  describe "the same code with two engines / 同じコードを2つのエンジンで" $ do
    let book = guildBook 300
    -- the jobs give the same answers with regex-tdfa and MiniRegex
    -- 仕事の答えは、regex-tdfa でも MiniRegex でも同じ
    it "gives the same answers with regex-tdfa" $ do
      datesIn @Regex book `shouldBe` datesIn @TDFA.Regex book
      countGold @Regex book `shouldBe` countGold @TDFA.Regex book
      salesIn @Regex book `shouldBe` salesIn @TDFA.Regex book
      length (datesIn @Regex book) `shouldBe` 300
      countGold @Regex book `shouldBe` 152450
    -- but for gold|golden, POSIX takes the longest
    -- ただし gold|golden では、POSIX はいちばん長いものを選ぶ
    it "differs where POSIX takes the longest" $ do
      firstWord @Regex "gold|golden" "a golden scale"
        `shouldBe` Just "gold"
      firstWord @TDFA.Regex "gold|golden" "a golden scale"
        `shouldBe` Just "golden"
    -- and for ^ and $: regex-tdfa looks at each line, unless told not
    -- to; MiniRegex does so with the flag Multiline
    -- ^ と $ でも：regex-tdfa は、ことわりがなければ行ごとに見る。
    -- MiniRegex は、フラグ Multiline があれば、そうする
    it "differs where regex-tdfa looks at each line" $ do
      let roster = "name: Mira\nname: Ruby" :: Text
          names  = "^name: [A-Za-z]+$" :: String
          multi  = RB.makeRegexOpts (RB.CompOption [Multiline])
                     RB.defaultExecOpt names :: Regex
      RB.getAllTextMatches (roster RB.=~ names) `shouldBe` ([] :: [Text])
      RB.getAllTextMatches (roster TDFA.=~ names)
        `shouldBe` (["name: Mira", "name: Ruby"] :: [Text])
      RB.getAllTextMatches (RB.match multi roster)
        `shouldBe` (["name: Mira", "name: Ruby"] :: [Text])
  -- ANCHOR_END: portable

  -- ANCHOR: polish
  describe "the quasi-quoter / 準クォート" $ do
    -- [Q.re|…|] reads \d as it is
    -- [Q.re|…|] は \d を、そのまま読む
    it "finds the dates" $
      datesOf "2026-11-21: Mira; 2026-11-22: Ruby"
        `shouldBe` ["2026-11-21", "2026-11-22"]
    -- the same Regex as compile makes
    -- compile が作るのと同じ Regex
    it "is the same as compile" $
      source [Q.re|\d+ gold|] `shouldBe` "\\d+ gold"
    -- named groups: who, gold, and sometimes item
    -- 名前付きのグループ：who・gold と、ときどき item
    it "finds the sales" $
      salesOf "Mira sold 300 gold for herbs, Ruby sold 25 gold"
        `shouldBe` [ Sale "Mira" 300 (Just "herbs")
                   , Sale "Ruby" 25 Nothing ]
    -- digits that do not fit in an Int are not a sale (readMaybe would
    -- wrap them round to a minus number)
    -- Int に収まらない数字は、売り上げにしない（readMaybe だと、回りこんで
    -- 負の数になる）
    it "turns away gold that does not fit in an Int" $ do
      readInt "9223372036854775807" `shouldBe` Just maxBound
      readInt "9223372036854775808" `shouldBe` Nothing
      salesOf "Mira sold 9223372036854775808 gold" `shouldBe` []
      salesOfTyped "Mira sold 9223372036854775808 gold" `shouldBe` []

  describe "the typed groups / 型付きのグループ" $ do
    -- m.year is a Text, m.day a Maybe Text
    -- m.year は Text、m.day は Maybe Text
    it "gives the fields" $ do
      [ (m.year, m.month, m.day)
        | Just m <- [Typed.find datesTyped "on 2026-11 and 2026-11-21"] ]
        `shouldBe` [("2026", "11", Nothing)]
      [ (d.year, d.day) | d <- Typed.findAll datesTyped "2026-11-21" ]
        `shouldBe` [("2026", Just "21")]
    -- the same answers as with named
    -- named を使ったときと、同じ答え
    it "agrees with named" $
      forAll (listOf (elements ["Mira sold 300 gold", " for herbs", "x"]))
        $ \parts -> let line = T.concat parts
                    in salesOfTyped line === salesOf line
    -- ANCHOR: alwaysprop
    -- the groups said to be always set are set in every match
    -- 必ず使われると言ったグループは、どの一致でも使われている
    prop "always groups are always set" $
      checkCoverage $ withNumTests 2000 $
        forAll genGrouped $ \p ->
        forAll genAscii $ \t ->
          case compile p of
            Left _  -> discard
            Right r -> case findAllWithin 100000 r t of
              Left _   -> discard
              Right ms ->
                let always = Set.toList (alwaysGroups (tree r))
                in counterexample (show (p, t))
                 $ cover 20 (not (null always)) "some group always set"
                 $ cover 20 (length ms >= 2) "two matches or more"
                 $ and [ isJust (groupSpan n m) | m <- ms, n <- always ]
    -- ANCHOR_END: alwaysprop
    -- what the tree says, for a few patterns
    -- いくつかのパターンで、木が言うこと
    it "knows which groups are always set" $ do
      let always = Set.toList . alwaysGroups . tree . either (error . show) id . compile
      always "(a)(b)?" `shouldBe` [1]
      always "(a)|(b)" `shouldBe` []
      always "(?|(a)|(b))" `shouldBe` [1]
      always "(?:(a)|(b))c(d)+" `shouldBe` [3]
      always "(?=(a))(?!(b))a" `shouldBe` [1]

  -- ANCHOR: greptests
  describe "minigrep" $ do
    let view = View False False False False False Nothing
        dates = [Q.re|\d{4}-\d{2}|]
        text = "2026-11 Mira\nno date\n2026-12 Ruby 2027-01\n"
    -- the lines that match
    -- 合う行
    it "prints the lines that match" $
      grepText view dates text
        `shouldBe` Report ["2026-11 Mira", "2026-12 Ruby 2027-01"] 2 []
    -- -v, -c, -o, -n, and a name
    -- -v・-c・-o・-n と、ファイルの名前
    it "knows -v, -c, -o, -n" $ do
      printedLines (grepText view { viewInvert = True } dates text)
        `shouldBe` ["no date"]
      printedLines
        (grepText view { viewCount = True, viewName = Just "a.log" } dates text)
        `shouldBe` ["a.log:2"]
      printedLines
        (grepText view { viewOnly = True, viewNumbers = True } dates text)
        `shouldBe` ["1:2026-11", "3:2026-12", "3:2027-01"]
      printedLines
        (grepText view { viewOnly = True, viewInvert = True } dates text)
        `shouldBe` []
      -- -o leaves out the empty matches, as GNU grep does
      -- -o は、空の一致を書かない。GNU grep と同じ
      grepText view { viewOnly = True } [Q.re|x*|] "axxb"
        `shouldBe` Report ["xx"] 1 []
    -- the colors of GNU grep
    -- GNU grep と同じ色
    it "paints the matches" $
      printedLines (grepText view { viewColor = True } dates "on 2026-11.")
        `shouldBe` ["on \ESC[01;31m2026-11\ESC[m."]
    -- to choose a line, the first match is enough: the rest of the
    -- line may run out of steps, and the line is still chosen
    -- 行を選ぶには、最初の一致で足りる：行の残りでステップ数が尽きても、
    -- その行は選ぶ
    it "chooses a line by its first match" $ do
      let slow = [Q.re|a|(?:(b+)\1)+c|]
          line = "a" <> T.replicate 40 "b"
      grepText view slow line `shouldBe` Report [line] 1 []
      grepText view { viewCount = True } slow line `shouldBe` Report ["1"] 1 []
      grepText view { viewInvert = True } slow line `shouldBe` Report [] 0 []
      -- color, too: the first match is painted when the rest runs out
      -- 色を付けても：残りで尽きたら、最初の一致を塗る
      grepText view { viewColor = True } slow line
        `shouldBe` Report ["\ESC[01;31ma\ESC[m" <> T.drop 1 line] 1 []
      gaveUpLines (grepText view { viewOnly = True } slow line) `shouldBe` [1]
    -- the command line
    -- コマンドライン
    it "reads the command line" $ do
      let parse = getParseResult . execParserPure defaultPrefs settingsInfo
      fmap (\s -> (caseless s, countOnly s, pattern s, files s))
           (parse ["-ic", "gold", "a.log", "b.log"])
        `shouldBe` Just (True, True, "gold", ["a.log", "b.log"])
      fmap color (parse ["--color=never", "x"]) `shouldBe` Just ColorNever
      fmap color (parse ["--color=pink", "x"]) `shouldBe` Nothing
  -- ANCHOR_END: greptests
  -- ANCHOR_END: polish

  describe "learning from other lands / よその国に学ぶ" $ do
    -- the new starts: a text inside to step back from, and texts only
    -- 新しい始まり：戻る内側の文字列と、文字列だけのパターン
    it "sees a text inside, and a pattern of texts only" $
      map describePrefilter
        [ "\\d{4}-\\d{2}-\\d{2}", "[\\w.+-]+@[\\w-]+\\.[\\w.-]+"
        , "(\\w+) sold (\\d+) (\\w+)", "Mira|Ruby|Lam|Go", "(?i)perl"
        , "[a@]+@b" ]
        `shouldBe`
          [ ("\\d \\d \\d \\d, then \"-\"", "\"-\"")
          , ("[\\w.+\\-]+, then \"@\"", "\".@\"")
          , ("\\w+, then \" sold \"", "\" dlos\"")
          , ("only \"Mira\" \"Ruby\" \"Lam\" \"Go\"", "\"\"")
          , ("only 16 texts: \"PERL\" ... \"perl\"", "\"\"")
          , ("one of [a@]", "\"@b\"") ]
    -- texts only: the places are only where a text starts
    -- 文字列だけ：試す場所は、文字列の始まる所だけ
    it "tries only where a text starts" $
      triedPlaces "Mira|Ruby" "Mira and Ruby" `shouldBe` [0, 9]
    -- a run that could take the first character of the text: no start
    -- from the text (the possessive loops never make one today, so a
    -- program made by hand)
    -- 文字列の最初の文字を食べられる Run なら、内側の文字列からの始まりに
    -- しない（いまの自動の所有化は、そういう Run を作らないので、手で作る）
    it "does not step back over a run that takes the text" $ do
      let made c = Prog.programOf
            [ Prog.Take (Lit 'a'), Prog.TakeAll (Lit 'a')
            , Prog.Take (Lit c), Prog.Match ]
      innerOf (made '@') `shouldBe` Just ([Run (Lit 'a')], "@")
      innerOf (made 'a') `shouldBe` Nothing
    -- stepping back stops where the search began
    -- 戻るのは、探し始めた場所まで
    it "steps back no further than where the search began" $ do
      triedPlaces "\\w+@" "ab@ cd@" `shouldBe` [0, 4]
      fmap matchText (searchFrom (surely "\\w+@") "ab@" 1)
        `shouldBe` Just "b@"
      fmap matchText (searchFrom (surely "\\d{4}-") "12345-" 0)
        `shouldBe` Just "2345-"
    -- texts only: the first branch there wins, as with the VM
    -- 文字列だけ：VM と同じく、そこにある最初の枝が勝つ
    it "takes the first branch that is there" $ do
      map matchText (findAll (surely "Go|Gold") "Gold Go")
        `shouldBe` ["Go", "Go"]
      map matchText (findAll (surely "Gold|Go") "Gold Go")
        `shouldBe` ["Gold", "Go"]
      map matchText (findAll (surely "(?i)k") "kK\x212A")
        `shouldBe` ["k", "K", "\x212A"]
    -- the same answers as trying every place, with the VM
    -- 全部の場所を VM で試したときと同じ答え
    prop "finds what trying every place with the VM finds" $
      forAll (elements lessonPatterns) $ \p ->
        forAll (listOf (elements lessonChars)) $ \cs ->
        forAll (chooseInt (0, length cs)) $ \from ->
          let re = surely p
              t  = T.pack cs
          in  counterexample (T.unpack p) $
                (findAll re t === findAll (everywhere re) t)
                .&&. (searchWithin 20000 re t from
                        === searchWithin 20000 (everywhere re) t from)
    -- the guild's sales log: the same counts as before
    -- ギルドの売り上げのログ：前と同じ件数
    it "counts the same in the guild's sales log" $ do
      let book  = guildBook 2000
          count = length . flip findAll book
      [ count re == count (everywhere re)
        | p <- ["Mira|Ruby|Lam|GHC|Perl|Rust|Python|Go", "(?i)perl"]
        , let re = surely p ]
        `shouldBe` [True, True]
    -- the left end of the run is not the only start worth trying when
    -- a back reference reads what the run took
    -- Run が食べたものを後方参照が読むと、Run の左の端だけでは足りない
    it "tries every start with a back reference after the run" $ do
      fmap matchText (find (surely "(\\w+)@\\1") "ab@b")
        `shouldBe` Just "b@b"
      fmap matchText (find (surely "(\\w+)@(?=\\1)") "ab@b")
        `shouldBe` Just "b@"
    -- counting the texts stops at 65: (?i) with 24 a's is 2^24 texts
    -- 文字列を数えるのは 65 個まで：a が 24 個の (?i) は 2 の 24 乗個
    it "gives up on more than 64 texts at once" $ do
      fmap length (literalsOf (tree (surely ("(?i)" <> T.replicate 6 "a"))))
        `shouldBe` Just 64
      literalsOf (tree (surely ("(?i)" <> T.replicate 7 "a")))
        `shouldBe` Nothing
      done <- timeout 2000000 (evaluate (isJust (literalsOf
                (tree (surely ("(?i)" <> T.replicate 24 "a"))))))
      done `shouldBe` Just False
    -- findAll and findAllWithin take the runner of texts too, not the
    -- shared budget (one match, one step)
    -- findAll と findAllWithin も、文字列の走り方を使う（分け合う予算の道では
    -- なく。一致1つで1ステップ）
    it "walks a pattern of texts with no VM" $
      fmap (map matchText) (findAllWithin 1 (surely "abcdef") "abcdef")
        `shouldBe` Right ["abcdef"]
    -- a place with no text there costs no step: as many places as you
    -- like before the match, as with Prefix in the chapter before
    -- 文字列のない場所は、ステップに数えない。一致の前に場所がいくつあっても
    -- よい。前の章の Prefix と同じ
    it "counts the matches, not the places it looked at" $ do
      let es = T.replicate 10 "E " <> "Error"
      fmap (fmap matchStart) (findWithin 2 (surely "Error|Exception") es)
        `shouldBe` Right (Just 20)
      fmap (fmap matchStart) (findWithin 2 (surely "Error") es)
        `shouldBe` Right (Just 20)
      fmap (fmap matchStart)
        (findWithin 1 (surely "ab") ("b" <> T.replicate 10 "a"))
        `shouldBe` Right Nothing
  -- ANCHOR: dfa
  describe "the lazy DFA / lazy DFA" $ do
    -- what it takes, and what it leaves to the VM
    -- 引き受けるものと、VM にまかせるもの
    it "runs only what it can run" $
      map (canDfa . program . surely)
        [ "\\d{4}-\\d{2}-\\d{2}", "[\\w.+-]+@[\\w-]+\\.[\\w.-]+"
        , "Mira|Ruby|Lam|GHC|Perl|Rust|Python|Go", "(?i)perl"
        , "(\\w+) sold (\\d+) (\\w+)", "\\bgold\\b", "(a)\\1"
        , "a(?=b)", "a++a", "x*" ]
        `shouldBe` replicate 5 True ++ replicate 5 False
    -- the pattern backwards
    -- 逆向きのパターン
    it "turns a pattern backwards" $
      render (reversePattern (tree (surely "ab(c|de)+f")))
        `shouldBe` "f(c|ed)+ba"
    -- the same matches as the VM, on random patterns and texts
    -- でたらめなパターンと文字列で、VM と同じ一致
    prop "finds all that the VM finds" $
      forAll genTreeDfa $ \tr ->
        forAll genLines $ \t ->
          case compile (render tr) of
            Left _   -> property True
            Right re -> counterexample (T.unpack (render tr)) $
              classify (isJust (dfaFor re)) "by the DFA" $
                viaDfa re t === findAllVM re t
    prop "finds the first that the VM finds" $
      forAll genTreeDfa $ \tr ->
        forAll genLines $ \t ->
        forAll (chooseInt (0, T.length t)) $ \from ->
          case compile (render tr) of
            Left _   -> property True
            Right re -> counterexample (T.unpack (render tr)) $
              fromMaybe (searchFrom re t from) (dfaFind re t from)
                === searchFrom (everywhere re) t from
    prop "finds the guild's jobs as the VM does" $
      forAll (elements lessonPatterns) $ \p ->
        forAll (listOf (elements lessonChars)) $ \cs ->
          let re = surely p
              t  = T.pack cs
          in  counterexample (T.unpack p) (viaDfa re t === findAllVM re t)
    -- the groups, with the engine the regex chose, within its limit
    -- グループは、正規表現が選んだエンジンで、上限のうちに求める
    it "finds the groups with the engine the regex chose" $ do
      let re = surely "(a+)+c|a+b"
          t  = T.replicate 12 "a" <> "b"
          groupsOf r u = fmap matchGroups (firstViaDfa r u)
      canDfa (program re) `shouldBe` True
      groupsOf re t `shouldBe` fmap matchGroups (findVM re t)
      map matchGroups (viaDfa re t)
        `shouldBe` map matchGroups (findAllVM re t)
      -- with the backtracking VM and a small limit, the steps run out
      -- バックトラックの VM で、上限を小さくすると、ステップ数が尽きる
      let slow = re { engine = Backtracking, stepLimit = 1000 }
          long = T.replicate 30 "a" <> "b"
      r <- try (evaluate (length (show (groupsOf slow long))))
      r `shouldBe` Left (GaveUp 1000)
    -- past stateLimit states the DFA gives up, and the VM answers
    -- 状態が stateLimit を超えたら、DFA はあきらめ、VM が答える
    it "gives up past the states it may make" $ do
      let re = surely "(?:a|b)*a(?:a|b){12}"
          t  = abText 20000
      T.length t >= dfaMinBytes `shouldBe` True
      isJust (dfaFindAll re t) `shouldBe` False
      findAll re t `shouldBe` findAllVM re t
      find re t `shouldBe` findVM re t
    -- many different characters past ASCII: the moves are thrown away
    -- and found again (twice over the same characters), and the DFA
    -- still answers (with two states)
    -- ASCII の外の、ちがう文字がたくさん：移り先を捨てて求め直し（同じ
    -- 文字を2度）、DFA は答え続ける（状態は2つのまま）
    it "keeps going past the moves it may keep" $ do
      let re    = surely ".+"
          once' = T.pack (take (othersLimit + 10) ['\x10000' ..])
          t     = once' <> once'
          n     = 2 * (othersLimit + 10)
          spanOf m = (matchStart m, matchEnd m)
      fmap (fmap spanOf) (dfaFind re t 0) `shouldBe` Just (Just (0, n))
      fmap spanOf (find re t) `shouldBe` fmap spanOf (findVM re t)
    -- a short text: the VM, as the chapters before (the same answers)
    -- 短い文字列は、前の章までと同じく VM で（答えは同じ）
    it "takes the VM for a short text" $ do
      let re = surely "\\d{4}-\\d{2}"
      find re "on 2026-11-26" `shouldBe` findVM re "on 2026-11-26"
      dfaMinBytes `shouldBe` 4096
  -- ANCHOR_END: dfa
  -- ANCHOR: emojitests
  describe "emoji / 絵文字" $ do
    -- every \p{...} that is yes or no, and every \p{bc:...}: the same
    -- characters as the real PCRE2 10.49 (pcre2/tables.c asked it about
    -- every code point)
    -- はい・いいえの \p{...} と \p{bc:...} の全部：本物の PCRE2 10.49 と
    -- 同じ文字（pcre2/tables.c が、全部のコードポイントについて聞いた）
    -- ANCHOR: realprops
    it "knows every property of the real PCRE2, character for character" $ do
      names <- lines <$> readFile "pcre2/properties.names"
      real <- realRanges <$> readFile "pcre2/properties.out"
      length names `shouldBe` 81
      [ (n, oursOf n) | n <- names ]
        `shouldBe` [ (n, Map.findWithDefault [] n real) | n <- names ]
    -- ANCHOR_END: realprops
    -- \p{Emoji} is not "the emoji": 0 to 9, # and * are in it
    -- \p{Emoji} は「絵文字」ではない：0 から 9、#、* も入る
    it "finds digits with \\p{Emoji}, and not with \\p{Emoji_Presentation}" $ do
      map matchText (findAll (surely "\\p{Emoji}") "No.7 #1 ☀️")
        `shouldBe` ["7", "#", "1", "☀"]
      map matchText (findAll (surely "\\p{EPres}") "No.7 #1 ☀️ 🍣")
        `shouldBe` ["🍣"]
      map matchText (findAll (surely "\\p{ExtPict}") "No.7 #1 ☀️ 🍣")
        `shouldBe` ["☀", "🍣"]
    -- the official tests of Unicode 17.0: all 766 cut as they say
    -- Unicode 17.0 の公式のテスト：766 問とも、そのとおりに切る
    -- ANCHOR: official
    it "cuts GraphemeBreakTest.txt as Unicode does" $ do
      cases <- breakTests <$> readFile "ucd/GraphemeBreakTest.txt"
      length cases `shouldBe` 766
      [ c | c@(t, want) <- cases, map T.unpack (clusters (T.pack t)) /= want ]
        `shouldBe` []
    -- ANCHOR_END: official
    -- \X with findAll is the same as clusters
    -- findAll の \X は、clusters と同じ
    it "finds the clusters with \\X" $ do
      map matchText (findAll (surely "\\X") (family <> "🇯🇵👍🏽e\x301"))
        `shouldBe` [family, "🇯🇵", "👍🏽", "e\x301"]
      -- every matcher that runs \X: the VM, the ST VM, the
      -- continuations and the list of candidates
      -- \X を動かすマッチャーの全部：VM・ST の VM・継続・候補のリスト
      let post = family <> "🇯🇵👍🏽e\x301"
          firsts re t =
            [ fmap matchText (fromRight' (fst (searchCountingBy scanVM
                                               defaultLimit re t 0)))
            , fmap matchText (fromRight' (fst (searchCountingBy scanVMST
                                               defaultLimit re t 0)))
            , fmap matchText (searchFromCont re t 0)
            , fmap matchText (searchFromList re t 0) ]
          fromRight' = either (error . show) id
      firsts (surely "\\X") post `shouldBe` replicate 4 (Just family)
      firsts (surely "\\X{2}") ("👍🏽" <> family)
        `shouldBe` replicate 4 (Just ("👍🏽" <> family))
      firsts (surely "\\X\\X$") "a🇯🇵" `shouldBe` replicate 4 (Just "a🇯🇵")
      -- DEL is a Control, like the other ASCII controls (a shortcut
      -- before the tables): an accent after it is a cluster of its own
      -- DEL も、ほかの ASCII の制御文字と同じ Control（表を引く前の近道）。
      -- うしろのアクセントは、別のクラスター
      clusters "\DEL\x301" `shouldBe` ["\DEL", "\x301"]
      clusters "\t\x301" `shouldBe` ["\t", "\x301"]
      clusters "~\x301" `shouldBe` ["~\x301"]
    -- a \X that starts inside a row of regional indicators pairs with
    -- the ones before it (GB12, GB13; PCRE2 10.49 and Perl do so too)
    -- 国旗の字の途中から始まる \X は、手前の国旗の字と組になる
    -- （GB12・GB13。PCRE2 10.49 も Perl も、そうする）
    it "starts \\X inside a row of flags as PCRE2 does" $ do
      let flags = "🇯🇵🇫" :: Text
          first p = fmap matchText (find (surely p) flags)
      first ".\\X" `shouldBe` Just "🇯🇵"
      first "(?<=\\x{1F1EF})\\X" `shouldBe` Just "🇵"
      first "\\X\\z" `shouldBe` Just "🇫"
      first "^.\\X$" `shouldBe` Nothing
      first "^\\X\\X$" `shouldBe` Just "🇯🇵🇫"
    -- going back into \X+: MiniRegex cuts where UAX #29 cuts (the real
    -- PCRE2 10.49 gives a🇯 and a\x200D👩 here: it looks only at the
    -- two characters on each side when it steps back)
    -- \X+ を戻るとき：MiniRegex は UAX #29 の切れ目で戻る（本物の PCRE2
    -- 10.49 は、ここで a🇯 と a\x200D👩 を返す。戻るときは、両どなりの2文字
    -- しか見ない）
    it "steps back into \\X+ where Unicode cuts" $ do
      fmap matchText (find (surely "\\X+\\p{RI}") "a🇯🇵🇺🇸")
        `shouldBe` Just "a🇯🇵🇺"
      fmap matchText (find (surely "\\X+\\x{1F469}") "xa\x200D\x1F469")
        `shouldBe` Just "xa\x200D\x1F469"
      cases <- breakTests <$> readFile "ucd/GraphemeBreakTest.txt"
      and [ map matchText (findAll (surely "\\X") (T.pack t))
              == clusters (T.pack t)
          | (t, _) <- cases ] `shouldBe` True
    -- the real PCRE2 cuts in three other ways: with them, MiniRegex
    -- cuts all 3000 lines as the real one does, from every place
    -- 本物の PCRE2 は、3つのところで別に切る。それを写せば、3000 行の
    -- 全部を、どの場所から始めても、本物と同じに切る
    -- ANCHOR: likepcre2
    it "cuts like the real PCRE2, with PCRE2's three differences" $ do
      ins <- T.lines <$> TIO.readFile "pcre2/clusters.in"
      outs <- lines <$> readFile "pcre2/clusters.out"
      length ins `shouldBe` 3000
      length outs `shouldBe` length ins
      [ t | (t, o) <- zip ins outs, endsBy pcre2Breaks t /= o ] `shouldBe` []
      length [ t | (t, o) <- zip ins outs, endsBy breaksBefore t /= o ]
        `shouldBe` 400
    -- and with them, 43 of Unicode's tests come out otherwise
    -- それを写すと、Unicode のテストのうち 43 問がちがう答えになる
    it "with PCRE2's three differences, misses 43 of Unicode's tests" $ do
      cases <- breakTests <$> readFile "ucd/GraphemeBreakTest.txt"
      length [ c | c@(t, want) <- cases, cutBy pcre2Breaks t /= want ]
        `shouldBe` 43
    -- ANCHOR_END: likepcre2
    -- counting and cutting what a person sees
    -- 人が見る文字を数える・切る
    it "counts and cuts what a person sees" $ do
      T.length family `shouldBe` 5
      clusterCount family `shouldBe` 1
      T.take 2 (family <> "🇯🇵") `shouldBe` "👨\x200D"
      takeClusters 1 (family <> "🇯🇵") `shouldBe` family
      takeClusters 9 "🇯🇵" `shouldBe` "🇯🇵"
      map (`takeClusters` "abc") [-1, 0, 2, 9] `shouldBe` ["", "", "ab", "abc"]
      preview (-1) "abc" `shouldBe` "…"
    -- the emoji a person sees: whole clusters that start with a picture,
    -- not a picture inside a cluster (U+0600 is Prepend: GB9b)
    -- 人が見る絵文字：絵で始まるクラスターを丸ごと。クラスターの中の絵は
    -- 取らない（U+0600 は Prepend。GB9b）
    it "finds the emoji a person sees" $ do
      map emojiOf board
        `shouldBe` [["👍🏽"], [family, "🇯🇵"], ["☀\xFE0F"]]
      clusters "\x600👍🏽" `shouldBe` ["\x600👍🏽"]
      emojiOf "\x600👍🏽" `shouldBe` []
    -- \X runs on the backtracking VM only: it takes a cluster at once
    -- \X は、バックトラックの VM でだけ動く。クラスターを一度に食べるから
    it "runs \\X on the backtracking VM, and \\p{Emoji} anywhere" $ do
      engine (surely "\\X+") `shouldBe` Backtracking
      engine (surely "\\p{Emoji}+") `shouldNotBe` Backtracking
      fmap (const ()) (compileWith [Linear] "\\X+")
        `shouldBe` Left (NotLinear "cluster")
      isJust (dfaFor (surely "\\p{EPres}+")) `shouldBe` True
      isJust (dfaFor (surely "\\X+")) `shouldBe` False
      listing (program (surely "\\X{2}"))
        `shouldBe` T.unlines ["  0  cluster", "  1  cluster", "  2  match"]
    -- the mistakes, as PCRE2 10.49 tells them
    -- まちがい。PCRE2 10.49 と同じ
    it "tells the mistakes PCRE2 tells" $ do
      fmap (const ()) (compile "[\\X]")
        `shouldBe` Left (Invalid 3 "escape sequence is invalid in character class")
      fmap (const ()) (compile "(?<=\\X)a")
        `shouldBe` Left (Invalid 0 "length of lookbehind assertion is not limited")
      fmap (const ()) (compile "(?<=\\X{0})a")
        `shouldBe` Left (Invalid 0 "length of lookbehind assertion is not limited")
      fmap (const ()) (compile "\\p{bc:Arabic_Letter}")
        `shouldBe` Left (Invalid 20 "unknown property after \\P or \\p")
      fmap (const ()) (compile "\\p{emoji=yes}")
        `shouldBe` Left (Invalid 13 "unknown property after \\P or \\p")
    -- \X in random patterns: the two VMs take the same steps, and the
    -- list and the continuations give the same answer
    -- でたらめなパターンの中の \X：2つの VM が同じステップ数、候補のリストと
    -- 継続も同じ答え
    prop "the matchers agree on \\X" $
      forAll genTreeClusters $ \tr ->
        forAll (resize 8 genEmojiLines) $ \t ->
          let re = surely (render tr)
              st = searchCountingBy scanVMST 20000 re t 0
          in  counterexample (T.unpack (render tr)) $
                st === searchCountingBy scanVM 20000 re t 0
                  .&&. case fst st of
                    Left _       -> property True
                    Right answer -> answer === searchFromCont re t 0
                                      .&&. answer === searchFromList re t 0
    -- the tree comes back the same through render, \X and all
    -- render を通しても、\X ごと同じ木に戻る
    prop "writes \\X and the properties back" $
      forAll genTreeClusters $ \tr ->
        parsePattern [] (render tr) === Right tr
  -- ANCHOR_END: emojitests

  -- ANCHOR: answers
  describe "the training / トレーニング" $ do
    -- step 1: -x is the whole line
    -- ステップ1：-x は行の全体
    it "matches the whole line" $ do
      let r = either (error . show) id (compile (wholeLine "gold|silver"))
      map (isMatch r) ["gold", "silver", "gold coin", "old silver"]
        `shouldBe` [True, True, False, False]
      -- a \Q with no \E, and a comment under (?x), keep their )
      -- \E のない \Q と、(?x) のコメントも、) を飲みこまない
      let whole p = either (error . show) id (compile (wholeLine p))
      map (isMatch (whole "gold\\Q")) ["gold", "goldextra"]
        `shouldBe` [True, False]
      map (isMatch (whole "(?x)gold#comment")) ["gold", "goldextra"]
        `shouldBe` [True, False]
    -- step 2: the quasi-quoter with flags
    -- ステップ2：フラグつきの準クォート
    it "reads the flags" $ do
      isMatch [nocase|perl|] "PERL sold 7 Gold" `shouldBe` True
      options [nocase|perl|] `shouldBe` [Caseless]
    -- step 3: the year, from two typed regexes
    -- ステップ3：2つの型付きの正規表現から、年を
    it "reads the year of any typed regex" $ do
      fmap yearNumber (Typed.find datesTyped "on 2026-11-21")
        `shouldBe` Just (Just 2026)
      let slashed = [Q.typed|(?<day>\d\d)/(?<month>\d\d)/(?<year>\d{4})|]
      fmap yearNumber (Typed.find slashed "on 21/11/2026")
        `shouldBe` Just (Just 2026)
      let big = [Q.typed|(?<year>\d+)|]
      fmap yearNumber (Typed.find big "9223372036854775808")
        `shouldBe` Just Nothing
  -- ANCHOR_END: answers
