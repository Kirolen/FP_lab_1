-- Demonstration data only. --seed refuses to run on nonempty core tables.
INSERT INTO authors(id,first_name,last_name,email,department) VALUES
 (1,'Alice','Morgan','alice@example.test','Computer Science'),
 (2,'Daniel','Reed','daniel@example.test','Mathematics'),
 (3,'Emma','Clarke','emma@example.test',NULL);
-- next
INSERT INTO readers(id,first_name,last_name,email,student_group) VALUES
 (1,'James','Wilson','james@example.test','CS-41'),
 (2,'Olivia','Brown','olivia@example.test','CS-42'),
 (3,'Noah','Taylor','noah@example.test',NULL),
 (4,'Sophia','Evans','sophia@example.test','MA-41');
-- next
INSERT INTO publications(id,title,annotation,publication_type) VALUES
 (1,'Faculty Research News','A summary of recent research projects.','article'),
 (2,'Introduction to Haskell','An introduction to pure functions and type classes.','article'),
 (3,'Student Conference','A report from the annual student conference.','article'),
 (4,'Campus Map','A diagram of faculty buildings and classrooms.','graphic'),
 (5,'Research Infographic','A graphical summary of research topics.','graphic');
-- next
INSERT INTO publication_authors(publication_id,author_id) VALUES
 (1,1),(1,2),(2,1),(3,3),(4,2),(5,3);
-- next
INSERT INTO publication_files(publication_id,file_name,file_location,file_type) VALUES
 (1,'research.pdf','https://example.test/demo/research.pdf','application/pdf'),
 (2,'haskell.pdf','https://example.test/demo/haskell.pdf','application/pdf'),
 (2,'haskell.txt','https://example.test/demo/haskell.txt','text/plain'),
 (3,'conference.pdf','https://example.test/demo/conference.pdf','application/pdf'),
 (4,'campus.png','https://example.test/demo/campus.png','image/png'),
 (5,'infographic.png','https://example.test/demo/infographic.png','image/png');
-- next
INSERT INTO reviews(publication_id,reader_id,review_text) VALUES
 (1,1,'A useful overview.'),(2,2,'The examples are clear.'),(2,1,'Please add more exercises.');
-- next
INSERT INTO publication_views(publication_id,reader_id) VALUES
 (1,1),(1,1),(1,2),(2,1),(2,2),(2,3),(3,4),(4,2);
