#!/bin/bash
# Default Node DNS results to IPv4 first on Alpine musl.
#
# Node 17+ uses verbatim order, and musl returns ::1 before 127.0.0.1 for
# localhost. Servers that bind localhost (for example Vite preview during
# TanStack Start prerender) then listen on ::1 only, and Cloud build
# containers time out connecting to ::1.
#
# --dns-result-order is allowed in NODE_OPTIONS from Node 16.4.0. Skip the
# default when the current node rejects it. Leave a user-supplied
# --dns-result-order in place; Node uses the last occurrence of this flag.

if command -v node >/dev/null 2>&1; then
	case " ${NODE_OPTIONS:-} " in
	*" --dns-result-order"* | *" --dns_result_order"*) ;;
	*)
		if NODE_OPTIONS="--dns-result-order=ipv4first" node -e "" >/dev/null 2>&1; then
			export NODE_OPTIONS="--dns-result-order=ipv4first${NODE_OPTIONS:+ ${NODE_OPTIONS}}"
		fi
		;;
	esac
fi
