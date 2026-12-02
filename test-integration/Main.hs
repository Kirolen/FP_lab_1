{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import App.Config
import App.Database
import Control.Exception (IOException, finally, mask, try)
import Control.Monad (forM_, unless, void)
import Data.IORef
import Data.Int (Int64)
import Data.List (sort)
import qualified Data.Text as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import Database.MySQL.Base
import Database.Query
import Domain.Person
import Domain.Publication
import Domain.Review
import Domain.View
import Domain.Statistics
import qualified Repository.People as People
import qualified Repository.Publications as Publications
import qualified Repository.Reviews as Reviews
import qualified Repository.Views as Views
import qualified Repository.Statistics as Statistics
import System.Environment (getArgs)

assert :: String -> Bool -> IO ()
assert name passed = unless passed (ioError (userError ("FAIL: " ++ name)))

expectSqlError :: String -> IO a -> IO ()
expectSqlError name action = do
  result <- try (void action) :: IO (Either ERRException ())
  assert name $ case result of Left _ -> True; Right _ -> False

expectValidationError :: String -> IO a -> IO ()
expectValidationError name action = do
  result <- try (void action) :: IO (Either IOException ())
  assert name $ case result of Left _ -> True; Right _ -> False

remember :: IORef [Int64] -> IO Int64 -> IO Int64
remember ref action = mask $ \restore -> do
  identifier <- restore action
  modifyIORef' ref (identifier :)
  pure identifier

main :: IO ()
main = do
  args <- getArgs
  if args /= ["--run"] then putStrLn "Integration tests skipped. Use --test-options=--run with an initialized database."
  else do
    config <- loadDatabaseConfig >>= either (ioError . userError) pure
    withDatabase config integration

integration :: MySQLConn -> IO ()
integration conn = do
  stamp <- T.pack . show . (floor :: Double -> Integer) . (* 1000000) . realToFrac <$> getPOSIXTime
  authorRef <- newIORef []
  readerRef <- newIORef []
  publicationRef <- newIORef []
  let titlePrefix = "integration-" <> stamp
      person address = PersonInput "Test" "O'Connor" (address <> stamp <> "@example.test") Nothing
      file = FileInput "test.pdf" "https://example.test/test.pdf" "application/pdf"
      remove sql ref = readIORef ref >>= mapM_ (\identifier -> void $ run conn sql [MySQLInt64 identifier])
      cleanup = do
        remove "DELETE FROM publication_views WHERE publication_id=?" publicationRef
        remove "DELETE FROM reviews WHERE publication_id=?" publicationRef
        remove "DELETE FROM publication_files WHERE publication_id=?" publicationRef
        remove "DELETE FROM publication_authors WHERE publication_id=?" publicationRef
        remove "DELETE FROM publications WHERE id=?" publicationRef
        remove "DELETE FROM readers WHERE id=?" readerRef
        remove "DELETE FROM authors WHERE id=?" authorRef
      scenarios = do
        a <- remember authorRef $ People.addPerson conn AuthorKind (person "author-a-")
        b <- remember authorRef $ People.addPerson conn AuthorKind (person "author-b-")
        r <- remember readerRef $ People.addPerson conn ReaderKind (person "reader-")
        r2 <- remember readerRef $ People.addPerson conn ReaderKind (person "reader-two-")
        author <- People.getPerson conn AuthorKind a
        assert "author round trip" (author == Just (Person a (person "author-a-")))
        reader <- People.getPerson conn ReaderKind r
        assert "reader round trip" (reader == Just (Person r (person "reader-")))
        expectSqlError "duplicate email rejected" $ People.addPerson conn AuthorKind (person "author-a-")
        People.emailAvailable conn AuthorKind Nothing (email (person "author-a-")) >>= assert "existing email unavailable" . not
        People.emailAvailable conn AuthorKind Nothing (T.toUpper (email (person "author-a-"))) >>= assert "email check uses database collation" . not
        People.emailAvailable conn AuthorKind (Just a) (email (person "author-a-")) >>= assert "own email allowed while editing"
        People.emailAvailable conn AuthorKind (Just b) (email (person "author-a-")) >>= assert "other author's email unavailable" . not
        People.emailAvailable conn ReaderKind Nothing (email (person "author-a-")) >>= assert "email namespaces are separate"
        let editedPerson = (person "author-a-") { firstName = "Updated", extraInfo = Just "Science" }
        People.updatePerson conn AuthorKind a editedPerson >>= assert "author update"
        People.getPerson conn AuthorKind a >>= assert "updated author persisted" . (== Just (Person a editedPerson))
        People.updatePerson conn AuthorKind a editedPerson >>= assert "unchanged update still succeeds"
        People.updatePerson conn ReaderKind r ((person "reader-") { extraInfo = Just "CS-41" }) >>= assert "reader update"
        People.updatePerson conn ReaderKind (-1) (person "missing-") >>= assert "missing person update" . not
        let input = PublicationInput (titlePrefix <> " Students' research 🔬") "Round-trip annotation." Article [a,b] [file,file { fileName = "notes.txt", fileType = "text/plain" }]
        p <- remember publicationRef $ Publications.addPublication conn input
        stored <- Publications.getPublication conn p
        assert "publication and children round trip" $ case stored of
          Just value -> publicationDetails value == input { authorIds = sort [a,b] }
          Nothing -> False
        found <- Publications.searchPublications conn "Students' research 🔬" (Just a) (Just Article)
        assert "combined search" (p `elem` map publicationId found)
        Publications.searchPublications conn titlePrefix Nothing (Just Graphic) >>= assert "type filter" . null
        Publications.searchPublications conn "' OR 1=1 --" Nothing Nothing >>= assert "search input is data" . null
        Publications.searchPublications conn (titlePrefix <> "%") Nothing Nothing >>= assert "literal percent search" . null
        let rollbackInput = input { title = titlePrefix <> "-rollback", authorIds = [a,maxBound] }
        expectSqlError "invalid author insert" $ Publications.addPublication conn rollbackInput
        Publications.searchPublications conn (title rollbackInput) Nothing Nothing >>= assert "failed insert leaves no publication" . null
        expectSqlError "invalid author update" $ Publications.updatePublication conn p rollbackInput
        Publications.getPublication conn p >>= assert "failed update restores parent and children" . (== stored)
        expectValidationError "empty file list rejected" $ Publications.updatePublication conn p input { publicationFiles = [] }
        Publications.getPublication conn p >>= assert "validation failure changes nothing" . (== stored)
        let updated = input { title = titlePrefix <> "-updated", publicationType = Graphic, authorIds = [b], publicationFiles = [file { fileName = "map.png", fileType = "image/png" }] }
        Publications.updatePublication conn p updated >>= assert "publication update"
        changed <- Publications.getPublication conn p
        assert "replacement links and files persisted" (fmap publicationDetails changed == Just updated)
        assert "publication date preserved" (fmap publishedAt changed == fmap publishedAt stored)
        Publications.updatePublication conn (-1) updated >>= assert "missing publication update" . not
        expectSqlError "referenced author protected" $ run conn "DELETE FROM authors WHERE id=?" [MySQLInt64 b]
        let expectCounts identifier views unique reviews = do
              value <- Statistics.getStatistics conn identifier
              assert "statistics counts" $ case value of
                Just stats -> totalViews stats == views && uniqueReaders stats == unique && totalReviews stats == reviews
                Nothing -> False
        expectCounts p 0 0 0
        Statistics.getStatistics conn (-1) >>= assert "missing statistics" . (== Nothing)
        firstReview <- Reviews.addReview conn (ReviewInput p r "Reader's comment 🔬")
        initialReview <- Reviews.getReview conn firstReview
        assert "review round trip" (fmap reviewDetails initialReview == Just (ReviewInput p r "Reader's comment 🔬"))
        _ <- Reviews.addReview conn (ReviewInput p r "A second comment from the same reader.")
        _ <- Reviews.addReview conn (ReviewInput p r2 "Another reader's comment.")
        Reviews.listReviews conn p >>= assert "multiple reviews per reader" . ((== 3) . length)
        Reviews.updateReview conn firstReview "Edited comment." >>= assert "review update"
        editedReview <- Reviews.getReview conn firstReview
        assert "review edit preserves IDs and date" (editedReview == fmap (\review -> review { reviewDetails = (reviewDetails review) { reviewText = "Edited comment." } }) initialReview)
        Reviews.updateReview conn firstReview "Edited comment." >>= assert "no-op review update succeeds"
        Reviews.updateReview conn (-1) "Missing" >>= assert "missing review update" . not
        expectValidationError "blank review rejected" $ Reviews.addReview conn (ReviewInput p r " ")
        expectValidationError "blank review edit rejected" $ Reviews.updateReview conn firstReview " "
        Reviews.getReview conn firstReview >>= assert "invalid edit preserves review" . (== editedReview)
        expectSqlError "review missing reader" $ Reviews.addReview conn (ReviewInput p maxBound "Invalid reader")
        expectSqlError "review missing publication" $ Reviews.addReview conn (ReviewInput maxBound r "Invalid publication")
        firstView <- Views.recordView conn (ViewInput p r)
        secondView <- Views.recordView conn (ViewInput p r)
        _ <- Views.recordView conn (ViewInput p r2)
        assert "repeat views are separate events" (firstView /= secondView)
        expectCounts p 3 2 3
        expectValidationError "invalid view ID rejected" $ Views.recordView conn (ViewInput p 0)
        expectSqlError "view missing reader" $ Views.recordView conn (ViewInput p maxBound)
        expectSqlError "view missing publication" $ Views.recordView conn (ViewInput maxBound r)
        expectCounts p 3 2 3
        q <- remember publicationRef $ Publications.addPublication conn input { title = titlePrefix <> "-quiet", authorIds = [a], publicationFiles = [file] }
        expectCounts q 0 0 0
        Reviews.listReviews conn q >>= assert "empty review list" . null
        allStats <- Statistics.popularPublications conn
        let ownStats = filter (\stats -> statsPublicationId stats `elem` [p,q]) allStats
        assert "ranking preserves zero-activity publications" (map statsPublicationId ownStats == [p,q])
        assert "statistics include both material types" (map statsType ownStats == [Graphic,Article])
        -- Re-open the connection: persistence must not rely on process-local state.
        config <- loadDatabaseConfig >>= either (ioError . userError) pure
        withDatabase config $ \other -> do
          Statistics.getStatistics other p >>= assert "statistics persist across connections" . (== Just (PublicationStatistics p (title updated) Graphic 3 2 3))
          Reviews.getReview other firstReview >>= assert "review persists across connections" . (== editedReview)
        forM_ ["reviews","publication_views"] $ \table -> do
          -- Only fixed test-owned identifiers are interpolated; user input never is.
          let sql = if table == ("reviews" :: String)
                then "INSERT INTO reviews(publication_id,reader_id,review_text) VALUES (?,?,'test')"
                else "INSERT INTO publication_views(publication_id,reader_id) VALUES (?,?)"
          expectSqlError (table ++ " foreign key") $ run conn sql [MySQLInt64 (-1), MySQLInt64 r]
  scenarios `finally` cleanup
  Publications.searchPublications conn titlePrefix Nothing Nothing >>= assert "test publication cleanup" . null
  putStrLn "Integration checks passed: persistence, filters, constraints, rollback, reviews, repeated views, distinct readers and zero-activity statistics. Test records removed."
