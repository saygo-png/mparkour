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
#   run       the id of a run that uploaded that artifact, or nothing
#
# `main` finds nothing while one of the caches KEY is missing: only its runs save
# caches, so it has to do the work then. Neither does a run started by hand.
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

if [ "$GITHUB_EVENT_NAME" = workflow_dispatch ]; then
  exit
fi

if [ "$GITHUB_EVENT_NAME" = push ]; then
  for key in "$@"; do
    found=$(gh api --method GET "repos/$GITHUB_REPOSITORY/actions/caches" \
      -f key="$key" -f ref="$GITHUB_REF" --jq '.total_count')
    if [ "$found" = 0 ]; then
      echo "No cache $key: doing the work, to save it"
      exit
    fi
  done
fi

# Not from forks: their pull requests can run any workflow, and so upload
# anything under this name.
run=$(gh api --method GET "repos/$GITHUB_REPOSITORY/actions/artifacts" -f name="$artifact" \
  --jq '[.artifacts[] | select((.expired | not) and .workflow_run.head_repository_id == .workflow_run.repository_id)][0].workflow_run.id // empty')
if [ -n "$run" ]; then
  echo "run=$run" >> "$GITHUB_OUTPUT"
  echo "Same files as in [an earlier run]($GITHUB_SERVER_URL/$GITHUB_REPOSITORY/actions/runs/$run): using its results." >> "$GITHUB_STEP_SUMMARY"
fi
echo "$artifact: ${run:-not found}"
