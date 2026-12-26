# Releasing wei

This procedure prepares the `wei`, `wei_eio`, and `wei_ppx` release. It is
written for the `0.1.0` release but applies to later lockstep versions.

The maintainer authorized the release documentation, annotated `0.1.0` tag,
and GitHub source release after verification. Opam submission is on hold.
The public fuzz campaign reached the approved 86,400 aggregate CPU-second
threshold. The independent engineering review passed on `5231d303` before
the landing-only changes. The separate private read-only pilot remains paused.

## Preconditions

The [release ledger](docs/knowledge/release-gates.md) records the seven gates,
the verified fuzz budget, and the commits covered by independent review.
Obtain targeted independent review of the release preparation changes and
green PR CI for all jobs, including OCaml 5.4 on macOS. After merging, verify
that the exact `main` tree matches the reviewed tree and that push CI is
green. Keep PRs #45 and #55 out of the tagged tree.

Start from a clean `main` whose CI is green:

```sh
git switch main
git pull --ff-only
git status --porcelain
dune build --profile ci @all @install @melange @check @fmt
dune runtest --force --profile ci
dune build @doc
./scripts/check-package-boundaries.sh
opam lint ./*.opam overlays/wei_camavel/*.opam
knp --root docs/knowledge validate --strict --check-links-from AGENTS.md
```

`dune-project` carries the shared `(version 0.1.0)`. `wei`, `wei_eio`, and
`wei_ppx` use `(= :version)`, and the generated opam files are committed.

## Annotated tag and archive

`dune-release tag` creates an annotated tag. The tag is `0.1.0`, matching the
version in `dune-project` and `CHANGELOG.md`. Use a disposable standalone
clone of the reviewed commit for rehearsal. Run `dune-release tag --dry-run
0.1.0`, then create an annotated tag named `0.1.0-rehearsal` in that clone.
Build the rehearsal archive with `--tag 0.1.0-rehearsal --pkg-version 0.1.0`.
If the release tag already exists, inspect its target and publication state
before proceeding.

```sh
dune-release tag 0.1.0
git cat-file -t refs/tags/0.1.0
git rev-parse 'refs/tags/0.1.0^{commit}'
```

The tag object type must be `tag`, and its peeled commit must match the
verified `main` commit. Never move a published tag.

`dune-release check` in version 2.3.0 expects a `lantern-wei.opam` file
because `lantern-wei` is the Dune project name. The three distributable
packages own the real opam metadata. Use the package build and tests
in `distrib` and lint the three manifests directly inside the archive.

```sh
dune-release distrib --tag 0.1.0 --pkg-version 0.1.0 \
  --pkg-names wei,wei_eio,wei_ppx --skip-lint
archive_dir=$(mktemp -d)
tar -xjf _build/lantern-wei-0.1.0.tbz -C "$archive_dir"
(cd "$archive_dir/lantern-wei-0.1.0" && opam lint wei.opam wei_eio.opam wei_ppx.opam)
shasum -a 256 _build/lantern-wei-0.1.0.tbz
```

## GitHub release

Push the verified annotated tag, then publish the checked archive with the
release notes.

```sh
git push origin refs/tags/0.1.0
gh release create 0.1.0 _build/lantern-wei-0.1.0.tbz \
  --verify-tag --title "Lantern Wei 0.1.0" --notes-file RELEASE_NOTES.md
```

The source archive contains the repository, including the optional overlay
sources. The package release covers `wei`, `wei_eio`, and `wei_ppx`.

## opam submission

Wait for separate approval before preparing and submitting registry
metadata. A future submission must use the verified GitHub archive for the
three standalone packages. The `wei_camavel` overlay uses a separate Dune
project and is outside this release.

## After the release

- Verify the remote tag, download the GitHub release asset, and compare its
  checksum to the local archive. Verify installation from the release source.
- Record the release commit and tag in `docs/knowledge/log.md` and update
  the public documentation with the verified release link.
