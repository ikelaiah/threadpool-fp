# Contributing to ThreadPool for Free Pascal

Thanks for your interest in improving this library! Contributions of all
sizes are welcome — bug reports, documentation fixes, new examples, and code.

## Ways to contribute

- 🐛 **Report a bug** — open an [issue](https://github.com/ikelaiah/threadpool-fp/issues) using the Bug Report template.
- 💡 **Request a feature** — open an issue using the Feature Request template.
- 📝 **Improve docs or examples** — these are especially appreciated and easy to start with.
- 🔧 **Fix a bug or add a feature** — see the workflow below.

## Prerequisites

- Free Pascal 3.2.2 or later
- Lazarus 4.0 or later (provides `lazbuild`)
- No external dependencies

## Building

Build the package:

```bash
lazbuild package/lazarus/threadpool_fp.lpk
```

Or compile a single example directly with FPC:

```bash
fpc "-Fu./src" examples/SimpleDemo/SimpleDemo.lpr
```

## Running the tests

```bash
lazbuild tests/TestRunner.lpi
# Windows
./tests/TestRunner.exe -a -p --format=plain
# Linux / macOS
./tests/TestRunner -a -p --format=plain
```

Set `THREADPOOL_TEST_TRACE=1` to include the bounded pool's setup and
teardown messages when diagnosing a failing test.

All tests should pass before you submit a change. The full suite normally takes
only a few seconds, although timing varies by machine.

CI runs the package build, the test suite, and all examples on Linux and
Windows for every pull request — please make sure your branch is green.

## Documentation changes

The online documentation at
[ikelaiah.github.io/threadpool-fp](https://ikelaiah.github.io/threadpool-fp/)
is built from the Markdown in `docs/`. When you change documentation:

- Keep every `.md` file under `docs/` listed in `docs/layout.json`, either as a
  navigation page or a hidden page.
- After moving or adding pages, update cross-links; the build fails on broken
  internal links.
- For new recipe programs under `examples/documentation/`, create a matching
  `.output` file and keep the code block in `docs/guides/recipes.md`
  byte-identical to the source program.
- See `tools/DOCUMENTATION.md` for the full workflow and verify locally with:

  ```bash
  python tools/test_build_docs.py
  python tools/test_check_docs.py
  python tools/check_docs.py
  python tools/build_all_docs.py --site-root site
  python tools/check_built_docs.py --site site
  ```

## Code style

- Use `{$mode objfpc}{$H+}{$J-}` at the top of new units and programs.
- Match the existing formatting: two-space indentation, `PascalCase` for
  types/methods, and a descriptive comment for non-obvious logic.
- **Filenames must match the `unit` identifier's casing exactly**
  (e.g. unit `ThreadPool.Simple` lives in `ThreadPool.Simple.pas`). This keeps
  the library compiling on case-sensitive filesystems like Linux.
- Keep the library dependency-free (FCL only).

## Pull request workflow

1. Fork the repo and create a branch off `main`
   (e.g. `feat/adaptive-threads` or `fix/queue-overflow`).
2. Make your change, including tests and/or an example where it makes sense.
3. Run the test suite locally and make sure it passes.
4. Update `CHANGELOG.md` and any relevant docs in `docs/`.
5. Open a pull request describing **what** changed and **why**.

## Publishing a release

Maintainers can run [Release](https://github.com/ikelaiah/threadpool-fp/actions/workflows/release.yml)
on `main` and enter the next stable version. Select **Rehearse only** to
preview the notes, manual and CI results without publishing.
See the [release guide](tools/RELEASING.md) for the CLI and recovery steps.

## Reporting security issues

For anything sensitive, please email the maintainer rather than opening a
public issue.

Thank you for helping make this library better! 🙏
