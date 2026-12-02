# Faculty Newspaper

A Haskell console application for managing a faculty newspaper with MySQL.

## Features

- Add, list and edit authors and readers.
- Manage articles and graphic materials with multiple authors and file references.
- Search publications by title, author and material type.
- Add and edit reader reviews.
- Record reading events, including repeated views.
- View publication statistics and rank materials by popularity.

The interface and sample data are in English. File entries store paths or URLs;
the application does not upload or download files.

## Requirements

- GHC 9.10.x and Cabal (tested with GHC 9.10.3 and Cabal 3.16.1.0).
- A running MySQL 8 server.
- A database and user with access to create tables and read/write records.

## Setup

Run commands from the project directory.

1. Create a MySQL database and database user.
2. Copy `.env.example` to `.env` and set your connection details:

   ```dotenv
   DB_HOST=127.0.0.1
   DB_PORT=3306
   DB_USER=faculty_app
   DB_PASSWORD=your_password
   DB_NAME=faculty_newspaper
   ```

   `.env` is excluded from Git. Keep credentials out of committed files.

3. Build the application and initialize the schema:

   ```powershell
   cabal build
   cabal run faculty-newspaper -- --init
   ```

4. Optionally load sample data into an empty database:

   ```powershell
   cabal run faculty-newspaper -- --seed
   ```

`--init` creates missing tables without deleting data. `--seed` refuses to run
when authors, readers or publications already exist.

On Windows, if MySQL is installed as the `MySQL80` service, start it from an
administrator PowerShell session when needed:

```powershell
Start-Service MySQL80
```

Use your actual service name if it differs. The application connects to MySQL;
it does not start the server itself.

## Usage

```powershell
cabal run faculty-newspaper
```

| Option | Action |
| --- | --- |
| No arguments | Open the interactive menu |
| `--init` | Create the database tables |
| `--seed` | Load sample records into empty core tables |
| `--status` | Check the connection and list tables |
| `--help` | Show command-line help |

Pass options after `--`, for example:

```powershell
cabal run faculty-newspaper -- --status
```

The main menu contains Authors, Readers, Publications, Reviews, Record a
reader's view, and Statistics. Use `0` to return or exit.

During editing, Enter keeps the current value. For optional department/group
fields, `-` clears the value. Type `:cancel` during a form to cancel without
saving. EOF exits the application.

Invalid fields are requested again without restarting the form. Email checks
also detect addresses already in use. Publication forms show available authors;
review and reading forms show publications and readers with their IDs. Choose
IDs from these lists. If the required records do not exist yet, the application
returns to the menu with instructions to add them first.

Opening publication details does not record a view. Use **Record a reader's
view** to register a reading event. Repeated reads count separately; unique
readers are counted once per publication. Review editing preserves the reader,
publication and creation time. Timestamps are displayed in UTC.

## Tests

Run configuration, domain and input tests without a database connection:

```powershell
cabal test config-tests domain-tests --test-show-details=direct
```

Run all tests, including MySQL integration and console scenarios:

```powershell
cabal test all --test-show-details=direct --test-options=--run
```

Database tests require an initialized schema and SELECT, INSERT, UPDATE and
DELETE permissions. They create uniquely named records and remove them after
the run, including on test failures. Auto-increment counters may advance.
Without `--run`, database scenarios are skipped explicitly.

## Project Structure

```text
app/              Application entry point
src/App/          Configuration, connection management and errors
src/Domain/       Data types and validation
src/Database/     Query helpers and schema initialization
src/Repository/   Database operations and transactions
src/UI/           Console menus and input handling
sql/              Schema and sample data
test/             Configuration tests
test-domain/      Domain and input tests
test-integration/ MySQL integration tests
test-cli/         Console tests
```

## License

BSD-3-Clause. See [LICENSE](LICENSE).
