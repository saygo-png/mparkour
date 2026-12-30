#!/usr/bin/env bash
# Deploys an artifact of actions/upload-pages-artifact to GitHub Pages. Unlike
# actions/deploy-pages, it takes one from any run, and notices within a second
# that the site is up.
#
#   .github/deploy-pages.sh ARTIFACT_ID
#
# Writes the site's address to $GITHUB_OUTPUT as page_url.
#
# Needs GH_TOKEN, with `pages: write`, and `id-token: write`.
set -euo pipefail

deployments=repos/$GITHUB_REPOSITORY/pages/deployments
token=$(curl --silent --show-error --fail -H "Authorization: Bearer $ACTIONS_ID_TOKEN_REQUEST_TOKEN" "$ACTIONS_ID_TOKEN_REQUEST_URL" | jq -r .value)
read -r id url <<<"$(gh api "$deployments" -F artifact_id="$1" -f pages_build_version="$GITHUB_SHA" -f oidc_token="$token" --jq '"\(.id) \(.page_url)"')"
echo "page_url=$url" >> "$GITHUB_OUTPUT"
for _ in {1..300}; do
  sleep 1
  status=$(gh api "$deployments/$id" --jq .status || echo unknown)
  echo "$status"
  case $status in
  succeed) exit ;;
  deployment_failed | deployment_content_failed | deployment_cancelled | deployment_lost) exit 1 ;;
  esac
done
exit 1
