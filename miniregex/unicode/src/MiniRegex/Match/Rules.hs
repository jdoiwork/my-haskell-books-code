-- ANCHOR: all
-- | The small rules that both matchers share: does one character fit
--   an atom, and does a place fit an anchor. The flags are in the tree
--   now, so the rules no longer need them.
-- 2つのマッチャーが使う、小さな決まり：1文字がアトムに合うか、場所が
-- アンカーに合うか。フラグは木の中に入ったので、決まりにはもう要らない
module MiniRegex.Match.Rules
  ( fitsChar
  , inClass
  , holds
  ) where

-- ANCHOR: imports
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T

import MiniRegex.Match.Cursor
import MiniRegex.Pattern.Syntax
import MiniRegex.Unicode (caseVariants, hasType, sameCase)
-- ANCHOR_END: imports

-- ANCHOR: char
-- 🔤 Does this character fit an atom of one character? (A group and a
--    back reference are not one character; the matchers see to them
--    themselves.)
-- この1文字は、1文字のアトムに合うか（グループと後方参照は1文字では
-- ないので、マッチャーが自分で見る）
fitsChar :: Atom -> Char -> Bool
fitsChar (Lit x)              c = c == x
fitsChar AnyChar              c = c /= '\n'
fitsChar Anything             _ = True
fitsChar (Class cls)          c = inClass False cls c
fitsChar (NoCase (Lit x))     c = sameCase x c
fitsChar (NoCase (Class cls)) c = inClass True cls c
fitsChar (NoCase a)           c = fitsChar a c
fitsChar (Group _ _)          _ = False
fitsChar (Backref _)          _ = False
-- ANCHOR_END: char

-- ANCHOR: class
-- 🔤 Is the character in the class? Without case, a or A is in [a-z]
--    when any of its other cases is in it. \d, [:alpha:] and \p{...}
--    look at the character itself, as PCRE2 does.
-- 文字は、文字の集まりに入っているか。大文字と小文字を区別しないなら、
-- ほかの形のどれかが入っていれば入っている。\d・[:alpha:]・\p{...} は、
-- PCRE2 と同じく、その文字そのものを見る
inClass :: Bool -> CharClass -> Char -> Bool
inClass noCase (CharClass neg is) c = neg /= any has (NE.toList is)
  where
    forms = if noCase then caseVariants c else [c]
    has (Single x)    = x `elem` forms
    has (Range a b)   = any (\f -> a <= f && f <= b) forms
    has (Builtin o t) = o /= hasType t c
-- ANCHOR_END: class

-- ANCHOR: anchor
-- ⚓ Does the place fit the anchor? ^ and $ with m fit at every line
--    (but ^ not after a newline that ends the text). Without m, the
--    parser has made them \A and \Z.
-- 場所がアンカーに合うか。m のある ^ と $ は、行ごとに合う（ただし ^ は、
-- 文字列を終える改行のうしろには合わない）。m がなければ、パーサーが
-- \A と \Z にしてある
holds :: Anchor -> Cursor -> Bool
holds LineStart c =
  at c == 0 || (before c == Just '\n' && not (T.null (rest c)))
holds LineEnd     c = T.null (rest c) || "\n" `T.isPrefixOf` rest c
holds TextStart   c = at c == 0
holds TextEnd     c = T.null (rest c)
holds LastLineEnd c = T.null (rest c) || rest c == "\n"
-- ANCHOR_END: anchor
-- ANCHOR_END: all
