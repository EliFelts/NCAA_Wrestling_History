#!/usr/bin/env bash
# Deploy the latest pushed main to wrestle620.com.
#
# Run from this Mac after pushing:   ./deploy.sh
# Needs the "wrestle620" entry in ~/.ssh/config (see DEPLOY.md).
#
# Pulls main on the server, rebuilds the image (only changed layers rebuild,
# so a code/data-only change takes about a minute), restarts the containers,
# and cleans up the old image.

set -euo pipefail

if [ -n "$(git status --porcelain --untracked-files=no)" ]; then
  echo "Note: you have uncommitted changes -- only what's pushed gets deployed."
fi
if [ "$(git rev-parse HEAD)" != "$(git rev-parse origin/main 2>/dev/null)" ]; then
  echo "Note: local HEAD differs from origin/main -- did you push?"
fi

ssh wrestle620 'set -e
  cd /opt/wrestle620
  git pull --ff-only
  echo "Deploying $(git log --oneline -1)"
  docker compose up -d --build
  docker image prune -f >/dev/null
  sleep 5
  docker compose ps --format "{{.Service}}: {{.Status}}"'

echo "Checking https://wrestle620.com ..."
code=$(curl -s -o /dev/null -w '%{http_code}' --max-time 20 https://wrestle620.com || true)
echo "HTTP $code"
