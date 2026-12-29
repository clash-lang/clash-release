#!/usr/bin/env bash
# Exercise the packaged CLI offline, including an independent rebase-merged release.
set -euo pipefail

tool=$(realpath "${1:?Pass the clash-release executable}")
tmp=$(mktemp -d)
work=${tmp}/repo
mkdir "${work}"
trap 'rm -rf "${tmp}"' EXIT
cp examples/independent.yaml "${work}/release.yaml"
cd "${work}"
git init -q
git config user.name "Release test"
git config user.email "release@example.org"

for pkg in compiler parser; do
  mkdir -p "${pkg}/changelog/entries"
  echo 'project: "clash-lang/example"' > "${pkg}/changelog/config.yaml"
  printf '%s\n' '---' 'no-links: true' '---' \
    '# HIGHLIGHT' 'Intro.' '' '## 64-bit support' 'Migration instructions.' \
    '## 2.0 migration' 'Required change.' '## 2.0.0 users' 'More details.' \
    '## 0.1.0 - migration guide' 'For existing users.' \
    '# FIXED' 'Test note.' '' '## Migration' 'Keep this.' > "${pkg}/changelog/entries/test.md"
  printf '# Changelog\n\n## 0.1.0\n\nFirst release\n' > "${pkg}/CHANGELOG.md"
  cat > "${pkg}/${pkg}.cabal" <<EOT
cabal-version: 2.4
name: ${pkg}
version: 0.1.0
library
  build-depends: base
  default-language: Haskell2010
EOT
done
git add .
git commit -qm "Initial packages"
"${tool}" check
if "${tool}" --package parser prepare 0.1.3; then exit 1; fi
# A highlight must never introduce a second release boundary.
sed 's/^## 0.1.0 - migration guide$/## 0.1.0/' parser/changelog/entries/test.md > "${tmp}/entry"
mv "${tmp}/entry" parser/changelog/entries/test.md
git commit -qam 'Ambiguous highlight'
if "${tool}" --package parser prepare 0.1.1 2> "${tmp}/error"; then exit 1; fi
grep -F 'one release heading' "${tmp}/error"
git restore --source=HEAD~1 parser/changelog/entries/test.md
git commit -qam 'Clarify the heading'
"${tool}" --package parser prepare 0.1.1 --dry-run > "${tmp}/prepared.patch"
git diff --exit-code
"${tool}" --package parser prepare 0.1.1
"${tool}" --package parser notes | grep -Fx 'Migration instructions.'
"${tool}" --package parser notes | grep -F 'Keep this.'
git diff --binary | cmp - "${tmp}/prepared.patch"
rm "${tmp}/prepared.patch"
git diff --exit-code -- compiler
git commit -qam 'Prepare parser'
git commit -qm 'Another commit in the push' --allow-empty
"${tool}" check --base HEAD~2 | grep -Fx tag=parser-v0.1.1
test -z "$("${tool}" check --base HEAD~1)"
"${tool}" --package parser prepare 0.1.1
git diff --exit-code
"${tool}" --package parser check --recover 0.1.1 | grep -Fx package=parser
# Recovery must not bypass ordinary checks on the other package.
printf '## 1.0.0\nAhead of the manifest\n' > compiler/CHANGELOG.md
if "${tool}" --package parser check --recover 0.1.1; then exit 1; fi
git restore compiler/CHANGELOG.md
git tag parser-v0.1.1
test -z "$("${tool}" check --base HEAD~2)"
if "${tool}" --package parser prepare 0.1.1; then exit 1; fi
