{- |Support of ADT of terms where some of them have 1 String
arg (called "message"), others - no args. It allows to map a string
content of those terms having a message, to extract it, to
"stack" them (think about ADT for errors). Think about terms
as about errors, for example:

```
> stackMessages (ConnectError "c") [QueryError "q1", QueryError "q2"] (BeginError "b")
ConnectError: c: QueryError: q1: QueryError: q2: BeginError: b

> stackMessages (ConnectError "") [QueryError "q1",QueryError "q2"] (BeginError "b")
ConnectError: QueryError: q1: QueryError: q2: BeginError: b

XXX Prefixing with the same error and without a message does not duplicate it
> stackMessages (ConnectError "") [ConnectError "q1",QueryError "q2"] (BeginError "b")
ConnectError: q1: QueryError: q2: BeginError: b
```

-}

module TermMessage
  (class Unmake
  ,unmake
  ,Delim(..)
  ,defaultDelim
  ,getMessage
  ,mapMessage
  ,isNullaryTerm
  ,showTerm
  ,showTerm'
  ,stackMessages
  ,stackMessage
  ) where

import Prelude

import Data.String.Common as StringCommon
import Data.String.Pattern as StringPattern
import Data.Maybe (Maybe, maybe, isNothing)
import Data.Either (Either, either)
import Data.FoldableWithIndex (foldMapWithIndex)
import Data.Tuple.Nested ((/\), type (/\))


class Unmake e where
  unmake :: e -> String /\ (String -> e) /\ (Maybe String)


-- |Maps the message inside the ADT
mapMessage
  :: forall e. Unmake e => (String -> String) -> e -> e
mapMessage f e =
  let
    _ /\ term /\ mbMsg = unmake e
  in term $ maybe "" f mbMsg


-- |Extracts the message
getMessage :: forall e. Unmake e => e -> Maybe String
getMessage e = let _ /\ _ /\ mbMsg = unmake e in mbMsg


newtype Delim = Delim String

defaultDelim :: Delim
defaultDelim = Delim ": "


-- |Helper-function showing either only the name
-- |of term (if no message) or the name and the
-- |message additionally (as "termName: message")
showTerm' :: Delim -> String -> String -> String
showTerm' (Delim delim) termName message =
  let
    message' = StringCommon.trim message
    termName' = StringCommon.trim termName
    res =
      if StringCommon.null message'
        then termName'
      else if StringCommon.null termName'
        then message'
      else termName' <> delim <> message'
  in res


-- |Similar to `showTerm'` but extract all info using `Unmake`
showTerm :: forall e. Unmake e => Delim -> e -> String
showTerm delim e =
  let
    termName /\ _ /\ mbMsg = unmake e
  in maybe termName (showTerm' delim termName) mbMsg


isNullaryTerm :: forall e. Unmake e => e -> Boolean
isNullaryTerm e = let _ /\ _ /\ mbMsg = unmake e in isNothing mbMsg


-- |Makes the head of `prefix` as the result term, other terms messages
-- |are the pre-history of it:
stackMessages
  :: forall e
   . Show e
  => Unmake e
  => Delim
  -> e
  -> Array e
  -> Either String e
  -> e
stackMessages (Delim delim) resultTerm history lastTerm =
  let
    strPrefix =
      foldMapWithIndex
        (\i e ->
          case i of
            0 | isNullaryTerm resultTerm -> e
            _                            -> delim <> e
        )
        (map show history <> [either identity show lastTerm])
    strPrefix' =
      if isNullaryTerm resultTerm
      then
        let
          resultTermName = show $ mapMessage (const "") resultTerm
        in
          StringCommon.replace
            (StringPattern.Pattern $ resultTermName <> delim)
            (StringPattern.Replacement "")
            strPrefix
      else strPrefix
  in
    mapMessage (_ <> strPrefix') resultTerm


stackMessage
  :: forall e
   . Show e
  => Unmake e
  => Delim
  -> e
  -> Either String e
  -> e
stackMessage delim resultTerm lastTerm
  = stackMessages delim resultTerm [] lastTerm
