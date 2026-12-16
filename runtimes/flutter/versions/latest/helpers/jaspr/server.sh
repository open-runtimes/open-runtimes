#!/bin/bash
# Fail build if any command fails
set -e
shopt -s dotglob

cd /usr/local/server/src/function/

if [ -z "$OPEN_RUNTIMES_START_COMMAND" ]; then
	[ -x ./app ] || chmod +x ./app
	# Code may be symlinked into the function path. Jaspr serves web/ from the
	# executable's directory only when Platform.script matches the resolved
	# executable, so start it by its resolved path.
	START_COMMAND="$(readlink -f ./app)"
else
	START_COMMAND="$OPEN_RUNTIMES_START_COMMAND"
fi

HOST=0.0.0.0 \
	PORT=3000 \
	exec $START_COMMAND
