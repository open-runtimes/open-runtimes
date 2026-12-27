#!/bin/bash
# Per-runtime knobs consumed by the shared SSR server.sh in
# runtimes/javascript/helpers/<framework>/server.sh.
#
# OPR_JAVASCRIPT_RUNNER      — the binary the shared script uses to launch SSR entries
# NODE_OPTIONS       — ensures user-owned http.createServer flows inherit the
#                      Open Runtimes contract via src/ssr/injections.mjs

export OPR_JAVASCRIPT_RUNNER="node"

# Keep user NODE_OPTIONS and the ipv4first default from start-prepare.
# shellcheck source=/dev/null
. /usr/local/server/helpers/javascript-runner/dns-result-order.sh

ssr_import='--import "/usr/local/server/src/ssr/injections.mjs"'
case " ${NODE_OPTIONS:-} " in
*" ${ssr_import} "*) ;;
*)
	export NODE_OPTIONS="${NODE_OPTIONS:+${NODE_OPTIONS} }${ssr_import}"
	;;
esac
unset ssr_import
