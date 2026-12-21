# Sourced by dependency-stack-qa.yml and the public checkout fixtures.
# Parse once, in installation order, including for explicit certification.
select_dependency_refs() {
  if [[ "$RELEASE_CERTIFICATION" == true || "$GITHUB_EVENT_NAME" == schedule ||
        ( "$GITHUB_EVENT_NAME" == push && ( "$GITHUB_REF" == refs/heads/release/* || "$GITHUB_REF" == refs/heads/master ) ) ||
        ( "$GITHUB_EVENT_NAME" == pull_request && ( "${GITHUB_HEAD_REF:-}" == release/* || "${GITHUB_BASE_REF:-}" == release/* || "${GITHUB_BASE_REF:-}" == master ) ) ]]; then
    local pins
    local -a refs
    pins="$(Rscript --vanilla - <<'RSCRIPT'
desc <- read.dcf("DESCRIPTION")[1L, ]
entries <- trimws(strsplit(desc[["Remotes"]], ",", fixed = TRUE)[[1L]])
expected <- c("antitrust", "coordination", "trade", "vertical")
parsed <- lapply(entries, function(entry) {
  match <- regexec("^luciu5/([^/@]+)@([[:xdigit:]]{40})$", entry, perl = TRUE)
  parts <- regmatches(entry, match)[[1L]]
  if (length(parts) != 3L) stop("Malformed or mutable DESCRIPTION Remote: ", entry)
  setNames(tolower(parts[3L]), parts[2L])
})
actual <- unlist(parsed, use.names = TRUE)
if (length(actual) != length(expected) || !setequal(names(actual), expected) ||
    anyDuplicated(names(actual))) {
  stop("competitiontoolbox DESCRIPTION must pin exactly antitrust, coordination, trade, and vertical")
}
cat(paste(actual[expected], collapse = "\n"), "\n", sep = "")
RSCRIPT
    )" || return 1
    mapfile -t refs <<< "$pins"
    [[ "${#refs[@]}" -eq 4 ]] || return 1
    if [[ "$RELEASE_CERTIFICATION" == true ]]; then
      local -a candidates=("$ANTITRUST_RELEASE_SHA" "$COORDINATION_RELEASE_SHA" "$TRADE_RELEASE_SHA" "$VERTICAL_RELEASE_SHA")
      local i
      for i in "${!refs[@]}"; do
        if [[ ! "${candidates[i]}" =~ ^[[:xdigit:]]{40}$ ]]; then
          echo "Release certification requires four explicit full dependency SHAs" >&2
          return 1
        fi
        if [[ "${candidates[i],,}" != "${refs[i]}" ]]; then
          echo "DESCRIPTION Remotes do not match the four exact release candidate SHAs" >&2
          return 1
        fi
      done
    fi
    ANTITRUST_REF="${refs[0]}"
    COORDINATION_REF="${refs[1]}"
    TRADE_REF="${refs[2]}"
    VERTICAL_REF="${refs[3]}"
  fi
}

clone_at_ref() {
  local repository="$1"
  local requested_ref="$2"
  local destination="$3"
  local commit=""
  local candidate=""

  git clone --quiet --no-checkout --filter=blob:none \
    "https://github.com/${repository}.git" "$destination" || return 1

  # A no-checkout clone stores branches under origin/*, while a
  # commit or tag may resolve directly.  Try each supported form.
  for candidate in \
    "$requested_ref" \
    "refs/remotes/origin/${requested_ref#refs/heads/}" \
    "refs/tags/${requested_ref#refs/tags/}"; do
    if commit="$(git -C "$destination" rev-parse --verify \
        --end-of-options "${candidate}^{commit}" 2>/dev/null)"; then
      break
    fi
    commit=""
  done

  if [[ -z "$commit" ]]; then
    echo "Cannot resolve $repository ref '$requested_ref'" >&2
    return 1
  fi

  git -C "$destination" checkout --quiet --detach "$commit" || return 1
  local resolved_sha
  resolved_sha="$(git -C "$destination" rev-parse --verify HEAD)"
  [[ "$resolved_sha" == "$commit" ]] || return 1
  if [[ "$requested_ref" =~ ^[[:xdigit:]]{40}$ && "$resolved_sha" != "${requested_ref,,}" ]]; then
    echo "Wrong checkout for $repository" >&2
    return 1
  fi
  printf '%s' "$resolved_sha"
}
