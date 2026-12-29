#! /usr/bin/env bash

set -eu

branch=update-flake-inputs

if git ls-remote --exit-code origin "refs/heads/$branch"; then
  git fetch origin "$branch:$branch"
  if git diff-index --cached --quiet "origin/$branch"; then
    echo "No changes detected"
    exit
  fi
fi


git push origin "+HEAD:${branch}"

pulls_url="${FORGEJO_API_URL}/repos/${FORGEJO_REPOSITORY}/pulls"
if [ "$(curl --silent "${pulls_url}?state=open"| jq '.|any(.base.label == "main" and .head.label == "update-flake-inputs")')" = false ]; then
  printf 'header = "Authorization: token %s"\n' "$FORGEJO_TOKEN" | curl --silent --show-error --config - --request POST "$pulls_url" -F "head=$branch" -F 'title=Update flake inputs' -F base=main
fi

