module Preprocessor where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as T

loadExpressions :: FilePath -> IO [Text]
loadExpressions path = do
    raw <- T.readFile path
    let ls = T.lines raw
    pure (processLines ls)

isComment :: Text -> Bool
isComment t =
    case T.stripStart t of
        txt | Just (c,_) <- T.uncons txt -> c == '#'
        _ -> False

endsWithSlash :: Text -> Bool
endsWithSlash t =
    case T.unsnoc (T.stripEnd t) of
        Just (_, '\\') -> True
        _              -> False

processLines :: [Text] -> [Text]
processLines = go [] []
  where
    -- accCur = building logical line (maybe continued)
    -- accOut = finished expressions
    go accOut accCur [] =
        case accCur of
            []    -> reverse accOut
            stack -> reverse (T.concat stack : accOut)

    go accOut accCur (l:ls)
        | isComment l = go accOut accCur ls -- skip comments
        | endsWithSlash l =
              let trimmed = T.init l    -- drop final '\'
              in go accOut (accCur ++ [trimmed]) ls
        | otherwise =
              let finished = T.concat (accCur ++ [l])
              in go (finished:accOut) [] ls