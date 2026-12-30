# clash-release

A Haskell CLI and reusable GitHub Actions for releasing one or more Cabal
packages. The project keeps its own compiler matrix, tests and development shell.

## Make a release

- Run **Actions → Open release PR** on the release branch. Enter the version without `v`.
- Inspect each public Hackage candidate and its Haddocks. Merge the PR after CI passes.
- In the merged CI run, choose **Review deployments → hackage → Approve and deploy**.

The workflow publishes the tested files, tags the merged commit and creates a
GitHub release with the collected notes.

## Try it locally

From a clean checkout of a configured project, with this repository alongside it, run the following commands.

```sh
nix run ../clash-release -- check
nix run ../clash-release -- prepare 0.8.5 --dry-run
```

The preview prints a patch. Remove `--dry-run` to apply it to your checkout.
Preparation uses a temporary Git worktree, so a failed check leaves your
manifests and pending entries intact. It never uploads anything.

## Configure a project

Copy the appropriate file from [examples/projects](examples/projects) to
`release.yaml`. Declare every public package once, in dependency order. For
example, Protocols publishes the base package first.

```yaml
packages:
  - clash-protocols-base/clash-protocols-base.cabal
  - clash-protocols/clash-protocols.cabal
```

**Lockstep** is the default. All selected packages must share one version.
A bump updates their Cabal files, exact internal pins, the versioned Protocols
README link and the compiler's Sphinx version where present. One root
`CHANGELOG.md` supplies the notes for the `vX.Y.Z` tag.

**Independent** releases use [`version-policy: independent`](examples/independent.yaml).
Each package owns its changelog and qlog directory alongside its manifest.
Enter the package name in the workflow or run
`clash-release --package parser prepare 0.1.1`. Only that package changes.
It gets a tag such as `parser-v0.1.1`. Release one independent package per PR.
Its dependencies must already be available when testing the unpacked source.

### Changelogs

Run [`qlog init`](https://github.com/QBayLogic/qlog) next to `CHANGELOG.md` and
commit `changelog/entries/.gitkeep` so fresh clones have the directory. Set
your project name in `changelog/config.yaml`.

```yaml
project: "clash-lang/ghc-typelits-knownnat"
insert_before_pattern: '^## [0-9]'
```

Start `CHANGELOG.md` with a project title. List releases newest first under
`## A.B.C` headings. Run `qlog entry`
and commit the new file in `changelog/entries/`. Each new release needs at
least one entry. Use the next PVP minor or major version, e.g. `0.8.4` →
`0.8.5` or `0.9.0`. For a first release or a development version already in
Cabal, use that version to collect its first release heading.

### GitHub Actions

1. Publish this tool to a repository the callers can read. The templates assume
   `clash-lang/clash-release`. Pin all three references in the templates to the
   same reviewed full commit SHA in place of `REPLACE_WITH_COMMIT_SHA`.
2. Copy [release-pr.yml](examples/release-pr.yml) to `.github/workflows/`
   and point its recovery job at the local CI workflow. Merge the jobs and
   both `on.workflow_call.inputs` from [ci.yml](examples/ci.yml) into CI.
   Recovery passes `recover_version` and `package`. Include existing tests and
   release checks in `all.needs` and its result checks. Run `all` on PRs,
   pushes and recovery. Limit automatic cancellation to superseded PR runs.
3. Include the protected release branch in `push.branches`. By default this
   is the repository's default branch. To release from a maintenance branch,
   set the repository variable `RELEASE_BRANCH` to its name (e.g. `1.10`).
   Branch creation, ordinary manual runs and other branches only validate the
   project. The workflows target public `clash-lang` repositories on GitHub.com.
   The project's default `nix develop` shell supplies GHC and runs `cabal update`.
   The release CLI pins Cabal for packaging, tests, Haddocks and uploads.
4. Require **Release checks**, **All jobs finished**, the normal compiler checks
   and **Require branches to be up to date before merging**. The TypeLits plugins
   use [get-tested](https://github.com/Kleidukos/get-tested) to read the GHC
   matrix directly from each package’s Cabal `tested-with` field. Edit that
   field to change the compiler versions in CI.
5. Restrict both environments below to the release branch. Allow Actions to
   write release branches, PRs, tags and GitHub releases. Set the repository
   variable `HACKAGE_PUBLISH=true` only after configuring required reviewers.

| Environment | Credentials and approval |
| --- | --- |
| `release-pr` | `HACKAGE_CANDIDATE_TOKEN`. Treat it as a maintainer credential. For automatic PR checks, supply `RELEASE_PR_TOKEN` with contents and pull requests write access. The fallback uses the caller's GitHub token and may require approval to run CI. |
| `hackage` | `HACKAGE_TOKEN` and required reviewers for final publication. |

The reusable workflows build this tool from their own
[workflow commit](https://docs.github.com/en/actions/reference/workflows-and-actions/contexts#job-context).
The composite [check action](action.yml) runs in the caller's named **Release
checks** job. PRs verify the candidate sources. Pushes compare the entire push
against its previous tip, so rebase merges with multiple commits work too.

### Adoption notes

Land each package manifest and changelog on the base branch before adding
it to the release configuration. CI compares these files across commits.

- **Plugins** — Start from the qlog-enabled branches. Merge Extra's conversion
  to level-two version headings before enabling release checks. Otherwise the
  current heading looks like a new release. Move any draft notes into qlog.
- **Protocols** — Add qlog at the root and put the latest release first in
  the shared changelog.
- **Cores** — Reconcile the initial `0.1.0.0` placeholder with the manifest's
  `0.1.0`. Move the draft notes into qlog and keep only the title in
  `CHANGELOG.md` before preparing `0.1.0`. Address Cabal distribution checks
  including the custom setup bounds. Keep self-hosted tests on trusted pushes
  and recovery runs. Run **Release checks** on PRs in a separate GitHub-hosted
  workflow so forks cannot trigger self-hosted jobs. Give the check that builds
  the bundle on pushes and recovery a distinct name.
- **Compiler** — Remove the tag publisher and nightly candidate option on
  participating branches. Keep the nightly and HDL tests. In `ci.yaml`, replace
  `github.ref` in the workflow concurrency group with
  `github.event.pull_request.number || github.run_id`. Set `all.if` to
  `${{ !cancelled() }}` so pushes and recovery reach publication. Pass the same
  `flavor`, `nightly`, `mac_windows` and `fork_pr` inputs as a trusted push
  when calling `ci.yaml` for recovery. Rehearse all five packages first.

The CLI tests the unpacked packages together and builds Haddocks per library.
It ignores the development `cabal.project`. For **Compiler**, commit this
`cabal.release.project` at the root to limit the documented literals to
`d0` through `d9`. Omit the theme until `clash-prelude` ships
`doc/linuwial-wrap-types.css`.

```cabal
package clash-prelude
  haddock-options: --optghc="-optP -P"
  haddock-options: --optghc=-DHADDOCK_ONLY
```

For **Protocols**, use the same options in two package sections named
`clash-protocols-base` and `clash-protocols` to limit generated tuple instances.

## Uploads and recovery

| Situation | Action |
| --- | --- |
| Fixes needed while the PR is open | Land fixes on the release base and rerun **Open release PR** with the same version. Both candidate files are replaced. Manual branch edits stop the refresh. |
| Merged and nothing published | Run **Open release PR** with the current version to refresh from the current branch tip, including any later changes. This keeps the original notes and date and requires no pending qlog entries. Review the new candidates before approving the new CI run. |
| Any upload, tag or GitHub release failed | Choose **Re-run failed jobs** on the original run. The tested bundle is retained for 30 days. This also handles a tag created just before a GitHub release failed. |

For a local candidate, stage the prepared changes with `git add -u` before
bundling. The CLI packages a snapshot of the index and records both the commit
and tree. Final publication requires a clean checkout and its own merged build.

CI saves the merged bundle before checking Hackage. Once any source is live,
reuse that bundle. Rebuilding can change paths embedded in published Haddock
interfaces. To restore a candidate after partial publication or to exclude
later changes, check out the original merged commit. Download
the original run’s `release-<attempt>` artifact and extract it into `./bundle`.
Set `HACKAGE_TOKEN` to the candidate credential and run
`clash-release candidate ./bundle` to restore only the unpublished candidates.
For independent releases, select the same package with `--package NAME`.
Review the printed links, then rerun the failed jobs on the original run
and approve publication.

For manual inspection, run these from the project root with GHC on PATH.

```sh
clash-release bundle ./bundle
clash-release status ./bundle
```

Only `candidate DIR` and `publish DIR` write to Hackage. They require
`HACKAGE_TOKEN`. Use the protected workflows for routine uploads.
`publish` verifies the commit, package list and checksums. For each unpublished
package it checks both candidate files. For packages already published it
checks Hackage directly and resumes any missing docs. Sources and rendered docs
must match exactly. The candidate and merged builds must each have a nonempty
`.haddock` interface, which can embed different temporary filenames. Upload
retries compare every file with the tested bundle, including the interface.
A conflict in any package blocks the whole upload plan.

Every Cabal upload gets up to three attempts with a
90-second timeout and waits of 5 and 15 seconds. The CLI checks Hackage before
retrying so a lost response does not trigger a duplicate upload.

## Develop the tool

```sh
nix build
nix develop -c cabal check
nix develop -c cabal test
bash test/prepare.sh ./result/bin/clash-release
```

The build runs the Haskell tests. The offline rehearsal checks independent
preparation, a multi-commit push, recovery and tag handling. The planner tests
include the interrupted Clash 1.10.3 release.

Licensed under [BSD-2-Clause](LICENSE).
