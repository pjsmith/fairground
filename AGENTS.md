# Agent Instructions

## Pull Request Workflow

- All changes to this repository **must** be made via a pull request targeting `main`. Do not commit or push directly to `main`.
- Pull requests **may be merged automatically** using the GitHub CLI (`gh pr merge`) once CI checks pass.

## Quality & Standards

- **No warnings policy:** Keep CI runs, linters (`clojure -M:lint`), formatting (`clojure -M:cljfmt check`), and GitHub Actions workflows free of warnings.
- Follow the project conventions documented in:
  - `docs/clojure.md`
  - `docs/architecture.md`
  - `docs/technology.md`
