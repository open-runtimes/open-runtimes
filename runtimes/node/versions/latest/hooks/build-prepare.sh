#!/bin/bash
# Fail build if any command fails
set -e
shopt -s dotglob

# Prefer IPv4 for localhost during install/build (SSR prerender, preview servers).
# shellcheck source=/dev/null
. /usr/local/server/helpers/javascript-runner/dns-result-order.sh
