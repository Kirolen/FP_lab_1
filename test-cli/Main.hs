{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import App.Config
import App.Database
import Control.Exception (finally)
import Control.Monad (unless, void)
import Data.List (isInfixOf, isPrefixOf, tails)
import qualified Data.Text as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import Database.MySQL.Base
import Database.Query
import Domain.Person
import Domain.Publication
import Domain.Review
import Domain.Statistics
import qualified Repository.People as People
import qualified Repository.Publications as Publications
import qualified Repository.Reviews as Reviews
import qualified Repository.Statistics as Statistics
import System.Environment (getArgs)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)

check :: String -> Bool -> IO ()
check message result = unless result (ioError (userError ("FAIL: " ++ message)))

occurrences :: String -> String -> Int
occurrences needle = length . filter (isPrefixOf needle) . tails

runCLI :: [String] -> String -> IO String
runCLI args input = do
  (code, output, errors) <- readProcessWithExitCode "faculty-newspaper" args input
  check ("CLI exit: " ++ errors) (code == ExitSuccess)
  pure (output ++ errors)

main :: IO ()
main = do
  help <- runCLI ["--help"] ""
  check "help" ("--init" `isInfixOf` help)
  args <- getArgs
  if args /= ["--run"] then putStrLn "CLI help passed. Database CLI checks skipped; use --test-options=--run."
  else do
    config <- loadDatabaseConfig >>= either (ioError . userError) pure
    withDatabase config scenarios

scenarios :: MySQLConn -> IO ()
scenarios conn = do
  stamp <- show . (floor :: Double -> Integer) . (* 1000000) . realToFrac <$> getPOSIXTime
  let address = "cli-" ++ stamp ++ "@example.test"
      secondAddress = "retry-" ++ stamp ++ "@example.test"
      pubTitle = "CLI publication " ++ stamp
      cleanup = do
        publications <- Publications.searchPublications conn (T.pack pubTitle) Nothing Nothing
        mapM_ (\publication -> do
          let identifier = MySQLInt64 (publicationId publication)
          void $ run conn "DELETE FROM publication_views WHERE publication_id=?" [identifier]
          void $ run conn "DELETE FROM reviews WHERE publication_id=?" [identifier]
          void $ run conn "DELETE FROM publication_files WHERE publication_id=?" [identifier]
          void $ run conn "DELETE FROM publication_authors WHERE publication_id=?" [identifier]
          void $ run conn "DELETE FROM publications WHERE id=?" [identifier]) publications
        void $ run conn "DELETE FROM authors WHERE email=?" [textValue (T.pack address)]
        void $ run conn "DELETE FROM authors WHERE email=?" [textValue (T.pack secondAddress)]
        void $ run conn "DELETE FROM readers WHERE email=?" [textValue (T.pack address)]
      runChecks = do
        menuOutput <- runCLI [] "invalid\n0\n"
        check "invalid menu recovers" ("Unknown option." `isInfixOf` menuOutput && "Goodbye." `isInfixOf` menuOutput)
        cancelled <- runCLI [] "1\n2\n:cancel\n0\n0\n"
        check "cancel returns to menu" ("cancelled" `isInfixOf` cancelled && "Goodbye." `isInfixOf` cancelled)
        created <- runCLI [] (unlines ["1","2","","CLI",replicate 101 'x',"Tester","invalid-email",address,replicate 201 'x',"Science","0","0"])
        check "author created through menu" ("Created ID" `isInfixOf` created)
        check "first name retried only for its error" (occurrences "First name:" created == 2)
        check "last name retried only for its error" (occurrences "Last name:" created == 2)
        check "email retry does not restart form" (occurrences "Email:" created == 2)
        authors <- People.listPeople conn AuthorKind
        author <- case filter ((== T.pack address) . email . personDetails) authors of
          [person] -> pure person
          _ -> ioError (userError "CLI author was not persisted.")
        check "retries preserve all person fields" (personDetails author == PersonInput "CLI" "Tester" (T.pack address) (Just "Science"))
        duplicate <- runCLI [] (unlines ["1","2","Second","Author",address,secondAddress,"","0","0"])
        check "duplicate email retries field" ("Email is already in use" `isInfixOf` duplicate && "Created ID" `isInfixOf` duplicate && occurrences "First name:" duplicate == 1)
        secondAuthors <- People.listPeople conn AuthorKind
        check "duplicate email recovery preserves names" (any (\p -> personDetails p == PersonInput "Second" "Author" (T.pack secondAddress) Nothing) secondAuthors)
        let authorID = show (personId author)
        edited <- runCLI [] (unlines ["1","3","abc",authorID,replicate 101 'x',"","Renamed","bad-email","",replicate 201 'x',"-","0","0"])
        check "invalid ID recovers and edit saves" ("Enter a positive ID." `isInfixOf` edited && "Saved." `isInfixOf` edited)
        afterEdit <- People.getPerson conn AuthorKind (personId author)
        check "Enter preserves value and '-' clears" $ case afterEdit of
          Just person -> firstName (personDetails person) == "CLI" && lastName (personDetails person) == "Renamed" && extraInfo (personDetails person) == Nothing
          Nothing -> False
        readerOutput <- runCLI [] (unlines ["2","2","CLI","Reader",address,"CS-41","0","0"])
        check "reader created through menu" ("Created ID" `isInfixOf` readerOutput)
        readers <- People.listPeople conn ReaderKind
        reader <- case filter ((== T.pack address) . email . personDetails) readers of
          [person] -> pure person
          _ -> ioError (userError "CLI reader was not persisted.")
        let readerID = show (personId reader)
        publicationOutput <- runCLI [] (unlines ["3","3","",pubTitle,"","CLI test annotation","video","article","9223372036854775807",authorID ++ "," ++ authorID,authorID,"","test.pdf","","https://example.test/cli.pdf","","application/pdf","maybe","n","0","0"])
        check "publication created through menu" ("Created publication ID" `isInfixOf` publicationOutput)
        check "publication retries stay within each field" (occurrences "Title:" publicationOutput == 2 && occurrences "Annotation:" publicationOutput == 2)
        check "author selection rejects missing and duplicate IDs" ("Choose author IDs from the list." `isInfixOf` publicationOutput && "IDs must not repeat." `isInfixOf` publicationOutput)
        results <- Publications.searchPublications conn (T.pack pubTitle) Nothing Nothing
        publication <- case results of
          [value] -> pure value
          _ -> ioError (userError "CLI publication was not persisted.")
        check "publication field recovery preserves complete input" (publicationDetails publication == PublicationInput (T.pack pubTitle) "CLI test annotation" Article [personId author] [FileInput "test.pdf" "https://example.test/cli.pdf" "application/pdf"])
        let pubID = show (publicationId publication)
        changedOutput <- runCLI [] (unlines ["3","4",pubID,replicate 256 'x',"","Updated annotation","video","graphic","9223372036854775807","","y","map.png","","https://example.test/map.png","image/png","n","0","0"])
        check "publication edit saved" ("Saved." `isInfixOf` changedOutput)
        stored <- Publications.getPublication conn (publicationId publication)
        check "edited publication persisted" $ case stored of
          Just value -> let details = publicationDetails value in
            annotation details == "Updated annotation" && publicationType details == Graphic
            && publicationFiles details == [FileInput "map.png" "https://example.test/map.png" "image/png"]
          Nothing -> False
        searched <- runCLI [] (unlines ["3","5",pubTitle,authorID,"graphic","0","0"])
        check "search through menu" (pubTitle `isInfixOf` searched)
        details <- runCLI [] (unlines ["3","2",pubID,"0","0"])
        check "details include author and file" ("CLI Renamed" `isInfixOf` details && "map.png" `isInfixOf` details)
        initialStats <- Statistics.getStatistics conn (publicationId publication)
        check "administrative details do not record a view" (fmap totalViews initialStats == Just 0)
        reviewOutput <- runCLI [] (unlines ["4","2","9223372036854775807",pubID,"9223372036854775807",readerID,"","Useful material.","0","0"])
        check "review created through menu" ("Created review ID" `isInfixOf` reviewOutput)
        check "review choices show labels and names" ("Available publications:" `isInfixOf` reviewOutput && pubTitle `isInfixOf` reviewOutput && "Available readers:" `isInfixOf` reviewOutput && "CLI Reader" `isInfixOf` reviewOutput)
        check "review text retry preserves selected IDs" (occurrences "Publication ID:" reviewOutput == 2 && occurrences "Reader ID:" reviewOutput == 2 && occurrences "Review text:" reviewOutput == 2)
        reviews <- Reviews.listReviews conn (publicationId publication)
        review <- case reviews of
          [value] -> pure value
          _ -> ioError (userError "CLI review was not persisted.")
        check "review selections persisted" (reviewDetails review == ReviewInput (publicationId publication) (personId reader) "Useful material.")
        reviewEdit <- runCLI [] (unlines ["4","3",show (reviewId review),"Updated feedback.","1",pubID,"0","0"])
        check "review edit and listing" ("Saved." `isInfixOf` reviewEdit && "Updated feedback." `isInfixOf` reviewEdit && "CLI Reader" `isInfixOf` reviewEdit)
        Reviews.getReview conn (reviewId review) >>= check "review edit persisted" . ((== Just "Updated feedback.") . fmap (reviewText . reviewDetails))
        viewOutput <- runCLI [] (unlines ["5","9223372036854775807",pubID,"9223372036854775807",readerID,"5",pubID,readerID,"6","2",pubID,"0","0"])
        check "view recording through menu" ("View recorded." `isInfixOf` viewOutput)
        check "view chooser displays available records" ("Available publications:" `isInfixOf` viewOutput && "Available readers:" `isInfixOf` viewOutput)
        check "console statistics are exact" ("Views: 2 | Unique readers: 1 | Reviews: 1" `isInfixOf` viewOutput)
        invalidView <- runCLI [] (unlines ["5",pubID,"9223372036854775807",":cancel","0"])
        check "invalid reader can be corrected or cancelled" ("Choose an ID from the list." `isInfixOf` invalidView && "cancelled" `isInfixOf` invalidView)
        currentStats <- Statistics.getStatistics conn (publicationId publication)
        check "invalid view does not affect statistics" (fmap (\stats -> (totalViews stats,uniqueReaders stats,totalReviews stats)) currentStats == Just (2,1,1))
        popularity <- runCLI [] (unlines ["6","1","0","0"])
        check "popularity output includes fixture" (pubTitle `isInfixOf` popularity)
        cancelledPublication <- runCLI [] (unlines ["3","3",pubTitle <> " cancelled","Annotation","article",authorID,"name.pdf","",":cancel","0","0"])
        check "cancel during field retry returns to menu" ("cancelled" `isInfixOf` cancelledPublication && "Goodbye." `isInfixOf` cancelledPublication)
        Publications.searchPublications conn (T.pack (pubTitle <> " cancelled")) Nothing Nothing >>= check "cancelled form creates no partial publication" . null
        _ <- runCLI [] (unlines ["1","3",authorID,"Unsaved name"])
        People.getPerson conn AuthorKind (personId author) >>= check "EOF mid-edit preserves stored values" . (== afterEdit)
        eofOutput <- runCLI [] ""
        check "EOF exits" ("Goodbye." `isInfixOf` eofOutput)
  runChecks `finally` cleanup
  putStrLn "CLI checks passed: add/edit/search, reviews, view recording, statistics, defaults, cancel, invalid input, EOF and persistence. Test records removed."
