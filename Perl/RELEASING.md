# Perl release checks

Commit fixes and their regression tests before preparing a release. Ensure
new files are tracked. A large passing test count on one Perl configuration
does not establish portability across other versions, numeric formats, or
operating systems.

## Review the preceding release

From `Perl/`, install the collector dependencies if necessary and run:

```sh
cpanm --installdeps cpantesters
perl cpantesters/fetch-reports.pl --version PREVIOUS_VERSION --check
```

This refreshes both distribution indexes and collects full FAIL, UNKNOWN,
and NA reports, with persistent caching and paced requests. PASS counts come
from the indexes; passing reports are not downloaded. Report archives default
to `cpantesters-reports/` beside the checkout, where release cleanups preserve
them. An incomplete fetch is not a successful review.

Investigate each non-pass report. Record its disposition, reason, and evidence
in `cpantesters/triage.json`. Accept `fixed` only when the patch and relevant
validation address the reported failure. Accept `external` only for a
documented support exclusion or environment issue. Leave unexplained failures
`open`; a failed reproduction alone does not establish an external cause.
New report GUIDs require review even when the text resembles an earlier fix.

Use an explicit published version. The CPAN Testers `/release` aggregate has
returned stale release lists during investigation; it is not a reliable
source for automatically choosing the latest published Sereal version.
Version-specific `/summary/DIST/VERSION` indexes and full reports were checked
against the matrix and saved web reports. See `cpantesters/README.md`.

## Required CI coverage

The stable **Perl release checks** job requires all of these to succeed:

- The existing native and threaded Perl matrix, including 5.14, 5.16, and 5.18.
- Long-double and quadmath builds whose Config values confirm wider NVs.
- Windows, including Strawberry Perl 5.24.4, with a failing `rm.exe` ahead of
  Unix utilities on PATH so the runner cannot hide that dependency.
- Existing 32-bit and macOS builds.
- Threaded and unthreaded ancillary source and packaged builds with
  Encoder/Decoder 7.009 or later, including parallel bundled dependencies,
  32-bit integers, long-double NVs and quadmath NVs.
- Offline collector/release-tool tests and the parallel Zstd build regression.

Keep all these jobs enabled. Configure branch protection to require the
`Perl release checks` status after the workflow is deployed. The release
script independently checks that this exact job actually ran successfully.
CPAN Testers is contacted during explicit release reviews, rather than on
every push and pull request.

## Prepare and publish

Run `perl fixver.pl VERSION REASON`, review all three changelogs, and inspect
the command chain it prints. It captures the preceding stable changelog
version explicitly, including when preparing a developer release.

Every release, including developer releases, must run
`./clean_regen_and_tidy` after the report review and before the clean
build/test/dist flow. This regenerates shared headers and constants and
formats the Perl sources, including maintainer tools and top-level scripts.
It requires `perltidy` from Perl::Tidy to be installed.
Review the resulting changes. Ensure new source files are tracked before
running it: its clean steps remove untracked and ignored files.

The generated chain performs the report review, regeneration and formatting,
clean build/test/dist flow, and mixed-Encoder compatibility matrix before
committing the release. Generation or formatting failures stop the chain. It
then pushes the release commit and uses `author_tools/check_release_ci.pl`
to wait for that exact commit's `ci.yml` push run and successful `Perl release
checks` job. It refuses uncommitted tracked changes, a different revision,
missing or skipped checks, failed CI, and a timeout. Tags and CPAN uploads
come after this gate. The helper requires an authenticated `gh` CLI.

Do not bypass a red gate to publish. If a gate stops the chain, resolve its
cause and continue from the appropriate step; do not create duplicate release
commits. For significant packaging changes, use a developer release and review
its CPAN Testers results before production publication, as described in
`AGENTS.md`.

After publication, review the new version's non-pass reports with the same
collector. Keep the local platform matrix and report-review records together:
neither one substitutes for the other.

## Bundled Zstd builds

For cross-compilation, bundled Zstd defaults to the selected Perl's
`Config{ar}`. Set `AR` while running `perl Makefile.PL`, or pass `AR=...`
to that command, to select a different archiver at configuration time.
At build time use `make AR=...` so the override reaches recursive builds.
A direct make in the bundled Zstd directory also honors environment `AR`.

## Ancillary distributions

Before releasing Path, Merger or Splitter, use a fresh checkout and build
Encoder and Decoder with the same Perl. From that checkout's `Perl/` directory,
run:

```sh
perl author_tools/test_ancillary.pl --jobs 8 --report /tmp/ancillary-corpus.json
```

The helper builds and tests all three projects, then extracts their
distributions into a temporary directory outside the repository and repeats
the parallel build and tests. It uses only the selected checkout's core blibs.
Use a fresh checkout so old archives and objects cannot mask missing files.
The `perl-ancillary` CI job runs this check with threaded and unthreaded Perl.
Finally, the helper runs the differential core, historical and bulk corpus
checks. Review the report's failures and reference-Decoder rejections; see
[`author_tools/README.ancillary.md`](author_tools/README.ancillary.md).

The ancillary versions are independent of the core release version. Review
their own changelogs and CPAN permissions before publishing. Select an unused
developer version for each distribution and update its version fields and
changelog before packaging. Keep the nested Path, Iterator and Tie module
versions consistent. For the current build and packaging changes, publish
developer releases first and review
CPAN Testers results before stable releases.

Release 7.011 is an exception. It makes every Sereal implementation, in every
language, able to read protocol v7, so every Perl distribution, the ancillary
ones included, takes version 7.011 and tests against the matching Encoder and
Decoder. Not every implementation writes v7: Objective-C still writes v2, and
Merger writes v6.

From 7.011 the other language ports carry the same release number, read as a
dotted version the way version.pm does: 7.011 is 7.11.0. The Go module path
ends in /v7, which Go requires before it accepts a v7 tag.
