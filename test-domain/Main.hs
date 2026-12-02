{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Monad (forM_, unless)
import Data.Either (isLeft, isRight)
import qualified Data.Text as T
import Domain.Person
import Domain.Publication
import Domain.Review
import Domain.View
import Domain.Statistics
import Domain.Validation
import System.Exit (exitFailure)
import UI.Input (parseId, parseIds, parseYesNo, parseSelection, parseSelections)

main :: IO ()
main = do
  forM_ checks $ \(name, passed) -> unless passed $ putStrLn ("FAIL: " ++ name) >> exitFailure
  putStrLn ("All " ++ show (length checks) ++ " domain checks passed.")

checks :: [(String, Bool)]
checks =
  [ ("valid person", isRight (validate person))
  , ("empty first name", isLeft (validate person { firstName = " " }))
  , ("empty last name", isLeft (validate person { lastName = "" }))
  , ("name length boundary", isRight (validate person { firstName = T.replicate 100 "a" }))
  , ("long name", isLeft (validate person { firstName = T.replicate 101 "a" }))
  , ("missing email local part", isLeft (validate person { email = "@example.test" }))
  , ("missing email domain", isLeft (validate person { email = "a@" }))
  , ("multiple email separators", isLeft (validate person { email = "a@b@c" }))
  , ("email whitespace", isLeft (validate person { email = "a b@example.test" }))
  , ("optional department", isRight (validate person { extraInfo = Nothing }))
  , ("blank optional value must be Nothing", isLeft (validate person { extraInfo = Just " " }))
  , ("oversize department", isLeft (validate person { extraInfo = Just (T.replicate 201 "x") }))
  , ("valid publication", isRight (validate publication))
  , ("blank title", isLeft (validate publication { title = " " }))
  , ("long title", isLeft (validate publication { title = T.replicate 256 "x" }))
  , ("empty annotation", isLeft (validate publication { annotation = "" }))
  , ("no authors", isLeft (validate publication { authorIds = [] }))
  , ("invalid author ID", isLeft (validate publication { authorIds = [0] }))
  , ("negative author ID", isLeft (validate publication { authorIds = [-1] }))
  , ("duplicate author", isLeft (validate publication { authorIds = [1,1] }))
  , ("multiple authors", isRight (validate publication { authorIds = [1,2] }))
  , ("no files", isLeft (validate publication { publicationFiles = [] }))
  , ("invalid nested file", isLeft (validate publication { publicationFiles = [file { fileLocation = "" }] }))
  , ("file location boundary", isRight (validate file { fileLocation = T.replicate 1000 "x" }))
  , ("oversize file location", isLeft (validate file { fileLocation = T.replicate 1001 "x" }))
  , ("blank MIME type", isLeft (validate file { fileType = " " }))
  , ("NUL rejected", isLeft (validate file { fileName = "a\0b" }))
  , ("graphic type", parseType " Graphic " == Right Graphic)
  , ("article type", parseType "article" == Right Article)
  , ("invalid type", isLeft (parseType "video"))
  , ("apostrophe accepted", isRight (validate publication { title = "Students' research" }))
  , ("Unicode accepted", isRight (validate publication { title = "Дослідження 🔬" }))
  , ("positive ID", parseId " 42 " == Right 42)
  , ("zero ID", isLeft (parseId "0"))
  , ("negative ID", isLeft (parseId "-3"))
  , ("ID overflow", isLeft (parseId "9223372036854775808"))
  , ("ID boundary", parseId "9223372036854775807" == Right maxBound)
  , ("invalid ID text", isLeft (parseId "abc"))
  , ("comma-separated IDs", parseIds "1, 2,3" == Right [1,2,3])
  , ("empty ID list", isLeft (parseIds ""))
  , ("trailing comma", isLeft (parseIds "1,"))
  , ("repeated ID list", isLeft (parseIds "1,2,1"))
  , ("yes input", parseYesNo False " YES " == Right True)
  , ("no input", parseYesNo True "n" == Right False)
  , ("default no", parseYesNo False "" == Right False)
  , ("default yes", parseYesNo True "" == Right True)
  , ("invalid yes/no", isLeft (parseYesNo False "maybe"))
  , ("listed ID selected", parseSelection [2,5] " 5 " == Right 5)
  , ("unlisted ID rejected", isLeft (parseSelection [2,5] "4"))
  , ("empty selection rejected", isLeft (parseSelection [] "1"))
  , ("selection still validates number", isLeft (parseSelection [2] "abc"))
  , ("listed authors selected", parseSelections [1,3,7] "7, 1" == Right [7,1])
  , ("one missing author rejects list", isLeft (parseSelections [1,3] "1,2"))
  , ("duplicate selections rejected", isLeft (parseSelections [1,3] "1,1"))
  , ("empty author selection rejected", isLeft (parseSelections [1,3] ""))
  , ("email field validation matches domain", validateEmail (email person) == Right ())
  , ("valid review", isRight (validate (ReviewInput 1 2 "Helpful.")))
  , ("review publication ID", isLeft (validate (ReviewInput 0 2 "Helpful.")))
  , ("review reader ID", isLeft (validate (ReviewInput 1 (-1) "Helpful.")))
  , ("blank review", isLeft (validate (ReviewInput 1 2 " \t")))
  , ("NUL in review", isLeft (validate (ReviewInput 1 2 "a\0b")))
  , ("review length boundary", isRight (validate (ReviewInput 1 2 (T.replicate 16000 "a"))))
  , ("oversize review", isLeft (validate (ReviewInput 1 2 (T.replicate 16001 "a"))))
  , ("valid view", isRight (validate (ViewInput 1 2)))
  , ("view publication ID", isLeft (validate (ViewInput (-1) 2)))
  , ("view reader ID", isLeft (validate (ViewInput 1 0)))
  , ("empty ranking", null (rankStatistics []))
  , ("ranking by views with stable ties", map statsPublicationId (rankStatistics
      [stats 4 0, stats 2 5, stats 3 1, stats 1 5]) == [1,2,3,4])
  ]
  where
    stats identifier views = PublicationStatistics identifier "Example" Article views 0 0
    person = PersonInput "Alice" "Morgan" "alice@example.test" Nothing
    file = FileInput "paper.pdf" "https://example.test/paper.pdf" "application/pdf"
    publication = PublicationInput "Research" "A research summary." Article [1] [file]
