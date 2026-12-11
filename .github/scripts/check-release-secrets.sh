#!/usr/bin/env bash
#
# Checks that the secrets used by the release (`sbt ci-release`) are usable:
#   - SONATYPE_USERNAME / SONATYPE_PASSWORD: the Sonatype Central user token is accepted
#   - PGP_SECRET / PGP_PASSPHRASE: the signing key can be imported, has not expired and can sign
#
# Nothing is published and no secret values are printed.
#
# On release builds (a `v*` tag) a definite problem fails the build before anything is compiled.
# On all other builds the outcome is only reported, the exit code is always 0.
#
# Usage: check-release-secrets.sh [--strict | --report]
#   --strict  fail on problems (default on `v*` tags)
#   --report  only report (default otherwise)

set -u -o pipefail

# any published artifact works, the request is only used to see whether the token is accepted
SONATYPE_CHECK_URL='https://central.sonatype.com/api/v1/publisher/published?namespace=app.tulz&name=tuplez-full_3&version=0.4.0'
EXPIRY_WARNING_DAYS=60

strict=false
problems=0
warnings=0
summary=()
work_dir=''

record() {
  summary+=("$1 $2")
  printf '  %-8s %s\n' "$1" "$2"
}

ok() { record 'OK' "$1"; }

warn() {
  warnings=$((warnings + 1))
  record 'WARNING' "$1"
  if [ -n "${GITHUB_ACTIONS:-}" ]; then echo "::warning title=Release secrets::$1"; fi
}

problem() {
  problems=$((problems + 1))
  record 'PROBLEM' "$1"
  if [ -n "${GITHUB_ACTIONS:-}" ]; then
    if $strict; then echo "::error title=Release secrets::$1"; else echo "::warning title=Release secrets::$1"; fi
  fi
}

format_date() { # epoch seconds -> yyyy-mm-dd (GNU date, then BSD date)
  date -u -d "@$1" +%Y-%m-%d 2>/dev/null || date -u -r "$1" +%Y-%m-%d
}

check_sonatype() {
  echo 'Sonatype Central token (SONATYPE_USERNAME, SONATYPE_PASSWORD)'
  if [ -z "${SONATYPE_USERNAME:-}" ] || [ -z "${SONATYPE_PASSWORD:-}" ]; then
    problem 'SONATYPE_USERNAME or SONATYPE_PASSWORD is not set'
    return
  fi
  local token code
  token=$(printf '%s:%s' "$SONATYPE_USERNAME" "$SONATYPE_PASSWORD" | base64 | tr -d '\n')
  if [ -n "${GITHUB_ACTIONS:-}" ]; then echo "::add-mask::$token"; fi
  # the header goes through a file so that the token does not show up in the process list
  printf 'Authorization: Bearer %s\n' "$token" > "$work_dir/sonatype-header"
  code=$(curl -s -o /dev/null -w '%{http_code}' --retry 3 --retry-delay 2 --max-time 30 -H @"$work_dir/sonatype-header" "$SONATYPE_CHECK_URL") || true
  rm -f "$work_dir/sonatype-header"
  case "$code" in
    200) ok 'Sonatype Central accepted the token' ;;
    401) problem 'Sonatype Central rejected the token (HTTP 401): generate a new user token at https://central.sonatype.com/account and update the SONATYPE_USERNAME and SONATYPE_PASSWORD secrets' ;;
    *) warn "could not verify the Sonatype Central token (HTTP ${code:-none})" ;;
  esac
}

check_keyservers() { # fingerprint
  # Sonatype Central looks up the public key on these servers to validate the signatures
  local fingerprint="$1" found='' expired='' name url
  local servers=(
    "keyserver.ubuntu.com|https://keyserver.ubuntu.com/pks/lookup?op=get&options=mr&search=0x$fingerprint"
    "keys.openpgp.org|https://keys.openpgp.org/vks/v1/by-fingerprint/$fingerprint"
    "pgp.mit.edu|https://pgp.mit.edu/pks/lookup?op=get&options=mr&search=0x$fingerprint"
  )
  local entry
  for entry in "${servers[@]}"; do
    name="${entry%%|*}"
    url="${entry#*|}"
    if curl -s -f --max-time 20 -o "$work_dir/public-key" "$url" && grep -q 'BEGIN PGP PUBLIC KEY BLOCK' "$work_dir/public-key"; then
      # the copy on the server can be older than the secret key (e.g. the expiry was extended but not published)
      rm -rf "$work_dir/keyserver-gnupg" && mkdir -m 700 "$work_dir/keyserver-gnupg"
      gpg --homedir "$work_dir/keyserver-gnupg" --batch --quiet --import "$work_dir/public-key" 2>/dev/null
      if gpg --homedir "$work_dir/keyserver-gnupg" --batch --list-keys --with-colons 2>/dev/null | awk -F: '$1 == "pub" && ($2 == "e" || $2 == "r") { bad = 1 } END { exit bad ? 0 : 1 }'; then
        expired="$expired $name"
      else
        found="$found $name"
      fi
    fi
  done
  if [ -n "$found" ]; then
    ok "the public key is published on:$found"
  elif [ -n "$expired" ]; then
    warn "the public key published on$expired is expired or revoked: publish the current public key (gpg --keyserver keyserver.ubuntu.com --send-keys $fingerprint)"
  else
    warn "could not find the public key $fingerprint on keyserver.ubuntu.com, keys.openpgp.org or pgp.mit.edu: Sonatype Central needs it on one of them to validate the signatures"
  fi
}

check_pgp() {
  echo 'PGP signing key (PGP_SECRET, PGP_PASSPHRASE)'
  if [ -z "${PGP_SECRET:-}" ]; then
    problem 'PGP_SECRET is not set'
    return
  fi
  if ! command -v gpg > /dev/null; then
    warn 'gpg is not installed, could not check the PGP key'
    return
  fi
  export GNUPGHOME="$work_dir/gnupg"
  mkdir -m 700 "$GNUPGHOME"

  # same pipeline as sbt-ci-release (the unquoted variable is intended)
  # shellcheck disable=SC2086
  if ! echo $PGP_SECRET | base64 --decode 2>/dev/null | gpg --batch --quiet --import 2>/dev/null; then
    problem 'PGP_SECRET could not be imported: it has to be the base64 encoded secret key (gpg --armor --export-secret-keys <key id> | base64 -w0)'
    return
  fi

  local fingerprint
  fingerprint=$(gpg --batch --list-secret-keys --with-colons 2>/dev/null | awk -F: '$1 == "fpr" { print $10; exit }')
  if [ -z "$fingerprint" ]; then
    problem 'PGP_SECRET does not contain a secret key'
    return
  fi
  ok "imported the secret key $fingerprint"

  # expiry of the key and subkeys that can sign
  local now line kind validity expires capabilities id
  now=$(date -u +%s)
  while IFS= read -r line; do
    IFS=: read -r kind validity _ _ id _ expires _ _ _ _ capabilities _ <<< "$line"
    case "$kind" in pub | sub) ;; *) continue ;; esac
    case "$capabilities" in *s*) ;; *) continue ;; esac
    if [ "$validity" = 'r' ]; then
      problem "the signing key $id is revoked"
    elif [ -z "$expires" ]; then
      ok "the signing key $id does not expire"
    elif [ "$expires" -le "$now" ]; then
      problem "the signing key $id expired on $(format_date "$expires"): extend it (gpg --edit-key, expire), publish the public key and update the PGP_SECRET secret"
    elif [ "$expires" -le $((now + EXPIRY_WARNING_DAYS * 86400)) ]; then
      warn "the signing key $id expires on $(format_date "$expires")"
    else
      ok "the signing key $id is valid until $(format_date "$expires")"
    fi
  done < <(gpg --batch --list-keys --with-colons 2>/dev/null)

  # sign and verify a file the way sbt-pgp does
  printf 'release secrets check\n' > "$work_dir/payload"
  if gpg --batch --yes --pinentry-mode loopback --passphrase-fd 3 --armor --detach-sign --output "$work_dir/payload.asc" "$work_dir/payload" 3<<< "${PGP_PASSPHRASE:-}" 2> "$work_dir/sign-errors" &&
    gpg --batch --verify "$work_dir/payload.asc" "$work_dir/payload" 2>/dev/null; then
    ok 'signed and verified a test file with the key and PGP_PASSPHRASE'
  elif grep -q -i 'bad passphrase' "$work_dir/sign-errors"; then
    problem 'could not sign with the key: PGP_PASSPHRASE is not the passphrase of the key in PGP_SECRET'
  else
    problem "could not sign with the key: $(grep -m1 '^gpg:' "$work_dir/sign-errors" | cut -c1-200)"
  fi

  check_keyservers "$fingerprint"
}

cleanup() {
  if [ -n "$work_dir" ]; then
    if [ -n "${GNUPGHOME:-}" ]; then gpgconf --kill gpg-agent 2>/dev/null; fi
    rm -rf "$work_dir"
  fi
}

main() {
  case "${GITHUB_REF:-}" in refs/tags/v*) strict=true ;; esac
  case "${1:-}" in
    --strict) strict=true ;;
    --report) strict=false ;;
    '') ;;
    *) echo "usage: $0 [--strict | --report]" >&2; exit 2 ;;
  esac

  if $strict; then
    echo 'Checking the release secrets (release build: problems fail the build)'
  else
    echo 'Checking the release secrets (report only)'
  fi

  if ! $strict && [ -z "${SONATYPE_USERNAME:-}${SONATYPE_PASSWORD:-}${PGP_SECRET:-}${PGP_PASSPHRASE:-}" ]; then
    echo '  The secrets are not available in this build (e.g. a pull request from a fork), nothing to check.'
    exit 0
  fi

  # a short path: gpg-agent does not work with long socket paths
  work_dir=$(mktemp -d /tmp/release-secrets.XXXXXX)
  chmod 700 "$work_dir"
  trap cleanup EXIT

  check_sonatype
  check_pgp

  local result
  if [ "$problems" -gt 0 ]; then
    result="Release secrets: $problems problem(s), $warnings warning(s) - a release would fail"
  elif [ "$warnings" -gt 0 ]; then
    result="Release secrets: no problems found, $warnings warning(s)"
  else
    result='Release secrets: OK'
  fi
  echo "$result"
  if [ -n "${GITHUB_STEP_SUMMARY:-}" ]; then
    {
      echo "### $result"
      echo
      printf -- '- %s\n' "${summary[@]}"
    } >> "$GITHUB_STEP_SUMMARY"
  fi

  if $strict && [ "$problems" -gt 0 ]; then exit 1; fi
  exit 0
}

if [ "${BASH_SOURCE[0]}" = "$0" ]; then main "$@"; fi
