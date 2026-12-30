#!/usr/bin/env bash
# Looks for a pull request run that already had good results for the same files,
# so that a run on `main` after a merge, or on a pull request whose files didn't
# change, needn't get them again.
#
#   .github/find-results.sh NAME [--without PATHSPEC]... [--caches KEY...]
#
# Writes to $GITHUB_OUTPUT:
#   artifact  NAME and a hash of the repository's files but those --without: the
#             name for a pull request's run to upload its results under
#   run       the id of a run that uploaded that artifact, or nothing. A run
#             started by hand finds nothing.
#   id        the id of the artifact
#   stale     true while one of the caches KEY is missing, but not on a pull
#             request, whose runs don't save caches
#
# Needs GH_TOKEN, with `actions: read`.
set -euo pipefail

name=$1
shift
pathspecs=(.)
while [ "${1-}" = --without ]; do
  pathspecs+=(":!$2")
  shift 2
done
if [ "${1-}" = --caches ]; then shift; fi

artifact=$name-$(git ls-files --stage -- "${pathspecs[@]}" | sha256sum | cut -c1-40)
echo "artifact=$artifact" >> "$GITHUB_OUTPUT"

if [ "$GITHUB_EVENT_NAME" != pull_request ]; then
  for key in "$@"; do
    # In the background, as each takes about a second.
    {
      found=$(gh api --method GET "repos/$GITHUB_REPOSITORY/actions/caches" \
        -f key="$key" -f ref="$GITHUB_REF" --jq '.total_count')
      if [ "$found" = 0 ]; then
        echo "No cache $key"
        echo "stale=true" >> "$GITHUB_OUTPUT"
      fi
    } &
  done
fi

if [ "$GITHUB_EVENT_NAME" = workflow_dispatch ]; then
  wait
  exit
fi

# Not from forks: their pull requests can run any workflow, and so upload
# anything under this name.
read -r run id < <(gh api --method GET "repos/$GITHUB_REPOSITORY/actions/artifacts" -f name="$artifact" \
  --jq '[.artifacts[] | select((.expired | not) and .workflow_run.head_repository_id == .workflow_run.repository_id)][0] // empty | "\(.workflow_run.id) \(.id)"') || true
if [ -n "$run" ]; then
  printf 'run=%s\nid=%s\n' "$run" "$id" >> "$GITHUB_OUTPUT"
  echo "Same files as in [an earlier run]($GITHUB_SERVER_URL/$GITHUB_REPOSITORY/actions/runs/$run): using its results." >> "$GITHUB_STEP_SUMMARY"
fi
wait
echo "$artifact: ${run:-not found}"
