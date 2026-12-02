-- Run with --init. This script creates missing tables and never drops data.
CREATE TABLE IF NOT EXISTS authors (
 id BIGINT AUTO_INCREMENT PRIMARY KEY,
 first_name VARCHAR(100) NOT NULL, last_name VARCHAR(100) NOT NULL,
 email VARCHAR(255) NOT NULL UNIQUE, department VARCHAR(200) NULL
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_unicode_ci;
-- next
CREATE TABLE IF NOT EXISTS readers (
 id BIGINT AUTO_INCREMENT PRIMARY KEY,
 first_name VARCHAR(100) NOT NULL, last_name VARCHAR(100) NOT NULL,
 email VARCHAR(255) NOT NULL UNIQUE, student_group VARCHAR(200) NULL,
 registered_at DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_unicode_ci;
-- next
CREATE TABLE IF NOT EXISTS publications (
 id BIGINT AUTO_INCREMENT PRIMARY KEY,
 title VARCHAR(255) NOT NULL, annotation TEXT NOT NULL,
 publication_type ENUM('article','graphic') NOT NULL,
 published_at DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP,
 INDEX idx_publication_title (title)
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_unicode_ci;
-- next
CREATE TABLE IF NOT EXISTS publication_authors (
 publication_id BIGINT NOT NULL, author_id BIGINT NOT NULL,
 PRIMARY KEY(publication_id,author_id),
 FOREIGN KEY(publication_id) REFERENCES publications(id) ON DELETE RESTRICT,
 FOREIGN KEY(author_id) REFERENCES authors(id) ON DELETE RESTRICT
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_unicode_ci;
-- next
CREATE TABLE IF NOT EXISTS publication_files (
 id BIGINT AUTO_INCREMENT PRIMARY KEY, publication_id BIGINT NOT NULL,
 file_name VARCHAR(255) NOT NULL, file_location VARCHAR(1000) NOT NULL,
 file_type VARCHAR(100) NOT NULL,
 FOREIGN KEY(publication_id) REFERENCES publications(id) ON DELETE RESTRICT
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_unicode_ci;
-- next
CREATE TABLE IF NOT EXISTS reviews (
 id BIGINT AUTO_INCREMENT PRIMARY KEY,
 publication_id BIGINT NOT NULL, reader_id BIGINT NOT NULL,
 review_text TEXT NOT NULL, created_at DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP,
 FOREIGN KEY(publication_id) REFERENCES publications(id) ON DELETE RESTRICT,
 FOREIGN KEY(reader_id) REFERENCES readers(id) ON DELETE RESTRICT
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_unicode_ci;
-- next
CREATE TABLE IF NOT EXISTS publication_views (
 id BIGINT AUTO_INCREMENT PRIMARY KEY,
 publication_id BIGINT NOT NULL, reader_id BIGINT NOT NULL,
 viewed_at DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP,
 INDEX idx_viewed_at (viewed_at),
 FOREIGN KEY(publication_id) REFERENCES publications(id) ON DELETE RESTRICT,
 FOREIGN KEY(reader_id) REFERENCES readers(id) ON DELETE RESTRICT
) ENGINE=InnoDB DEFAULT CHARSET=utf8mb4 COLLATE=utf8mb4_unicode_ci;
