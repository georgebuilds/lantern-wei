# Releasing wei

This procedure prepares the `wei`, `wei_eio`, and `wei_ppx` release. It is
written for the `0.1.0` release but applies to later lockstep versions.

**Current status: blocked.** The historical security fixes and the independently
reviewed submission acknowledgement fix have merged. Gate 6 still awaits
coordinator confirmation for the exact release candidate. Public-release
fuzzing has resumed. At resumption, the verified baseline was 18,060 historical
CPU-seconds on the 63-entry registry, with zero credited campaign seconds on
the expanded 65-entry registry. Gate 3 requires 24 hours of verified fuzzing.
The separate private read-only pilot remains paused.

## Preconditions

All seven gates in [the release ledger](docs/knowledge/release-gates.md) must
hold. The release coordinator explicitly confirms the independent review
coverage for the exact release candidate (gate 6) and the verified fuzz
budget and coverage (gate 3). After confirmation, obtain separate
authorization before tagging, creating the GitHub release, or submitting to
opam.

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

`dune-release` requires an annotated tag. The tag is `0.1.0`, matching the
version in `dune-project` and `CHANGELOG.md`.

```sh
dune-release tag 0.1.0
git tag -n99 0.1.0
```

If the tag already exists from an earlier attempt, inspect it before deleting
anything. Do not move a published tag.

```sh
dune-release check
dune-release distrib
```

## GitHub release

```sh
dune-release publish
```

This publishes the distribution archive and creates the GitHub release for the
annotated tag. It does not submit to opam.

## opam submission

```sh
dune-release opam pkg
dune-release opam submit --pkg wei --pkg wei_eio --pkg wei_ppx
```

The three packages share the same version. `wei_camavel` is deliberately
omitted until Camavel is in opam.

## After the release

- Confirm the opam pull request links to the tagged archive and passes the
  opam-repository checks.
- Leave `wei_camavel` unreleased and keep its separate Dune project.
- Record the release commit and tag in `docs/knowledge/log.md`.
- Update the publication status in `README.md` and `landing/llms.txt` after
  verifying the published artifacts.
