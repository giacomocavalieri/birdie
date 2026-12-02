# Changelog

## 2.0.3 - 2026-12-02

- Fixed deprecation errors from `gleam_stdlib`.

## 2.0.2 - 2026-07-16

- Updated the `glance` constraint to use the latest `v7.0.0`.

## 2.0.1 - 2026-06-15

- Fixed a bug where newline characters would be displayed as escaped when
  displaying a snapshot title containing one.

## 2.0.0 - 2026-05-03

- Birdie snapshots are now located under the `test/birdie_snapshots` directory.
  When running a `gleam run -m birdie` for the first time in an old project,
  birdie will automatically move any existing snapshot.
- The look of birdie's error messages has been improved.

## 1.5.5 - 2026-04-18

- Updated the `gleam_stdlib` constraint to allow using `v1.0.0`!

## 1.5.4 - 2026-01-28

- Improved the error message birdie produces when it can't open the temporary
  file due to not having the right permission.

## 1.5.3 - 2025-12-23 🎄 Happy Holidays!

- Fixed a bug that inadvertently made it so the `birdie.snap` function no longer
  supported the JavaScript target.

## 1.5.2 - 2025-12-11

- Updated the `glance` dependency to `>= 6.0.0 and < 7.0.0`.

## 1.5.1 - 2025-12-11

- The CLI has been improved with better error messages and a nicer overall look.
- Birdie now has better tooling to deal with stale snapshots. A stale snapshot
  is a snapshot that is no longer referenced by any snapshot test and so it
  could be safely removed.
  It's easy to end up having stale snapshots, especially when changing the name
  of a snapshot and forgetting to remove the olde one.
  The new `stale` command allows to:
  - `gleam run -m birdie stale check` to check if there's any stale snapshot
  - `gleam run -m birdie stale delete` to remove any stale snapshot

## 1.4.1 - 2025-09-28

- Updated the `edit_distance` dependency to `>= 3.0.0 and < 4.0.0`.

## 1.4.0 - 2025-08-20

- Birdie will generate valid snapshot files by adding an empty line at the end
  of each.

## 1.3.2 - 2025-07-28

- Stop using deprecated `int.digits` from `gleam_stdlib`.

## 1.3.1 - 2025-05-30

- Updated the `glance` dependency to `>= 5.0.0 and < 6.0.0`.

## 1.3.0 - 2025-05-16

- When reviewing snapshots with birdie there's now an option to hide the diff
  view.
- When running `gleam run -m birdie` birdie will now update all the accepted
  snapshots' info if they've been moved to a different module.

## 1.2.7 - 2025-04-27

- ⬆️ Update `glance` to `>= 2.0.0 and < 4.0.0`.

## 1.2.6 - 2025-02-16

- 🔥 Move ffi code to pure Gleam implementation.

## 1.2.5 - 2024-12-20

- ⬆️ Update `glance` to `>= 2.0.0 and < 3.0.0`.

## 1.2.4 - 2024-11-20

- ⬆️ Update `stdlib` to `>= 0.43.0 and < 1.0.0` and remove deprecated code.

## 1.2.3 - 2024-09-06

- 🐛 Fixed a bug where birdie would strip `\r\n` out of a snapshot content

## 1.2.2 - 2024-09-06

- 🐛 Fixed a bug where snapshot tests would fail on Windows

## v1.2.1 - 2024-08-20

- ⬆️ Update `stdlib` to `>= 0.40.0 and < 1.0.0`

## v1.2.0 - 2024-08-12

- ✨ Birdie can now suggest and run the correct command if it can tell you've
  made a typo

## v1.1.8 - 2024-05-28

- ⬆️ Update `stdlib` to `>= 0.39.0 and < 1.0.0`

## v1.1.7 - 2024-05-28

- ⬆️ Update `simplifile` to `>= 2.0.1 and < 3.0.0`

## v1.1.6 - 2024-05-28

- ⬆️ Change dependencies constraints

## v1.1.5 - 2024-05-10

- 🧑🏻‍💻 No longer fail the process review if Glance cannot parse a test module.
  Instead, title data will simply be omitted.

## v1.1.4 - 2024-04-26

- 🐛 Ignore non Gleam files in the test directory

## v1.1.3 - 2024-04-20

- ⬆️ Update glance dependency

## v1.1.2 - 2024-04-11

- 🐛 Make sure no snapshot with an empty title is accepted

## v1.1.1 - 2024-04-07

- ⬆️ Update filepath from `~> 0.1` to `~> 1.0`
- ➖ Drop `gap` dependency
- ➖ Drop `gleeunit` dependency

## v1.1.0 - 2024-03-12

- ✨ Fail the review if there are tests with duplicate titles

## v1.0.4 - 2024-02-01

- ➖ Drop the `glam` dependency

## v1.0.3 - 2024-02-01

- 🧑🏻‍💻 Improve diffs look

## v1.0.2 - 2024-01-28

- 📝 Improve `birdie.main` documentation

## v1.0.1 - 2024-01-27

- 🐛 Fix a bug with js FFI code

## v1.0.0 - 2024-01-27

- 🎉 First release!
