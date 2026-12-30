#!/bin/bash
# Stop the JIT at C1: on a small CPU share, C2 compilation slows the cold start.
# Same default as AWS Lambda's Java 17+ runtimes, and like Lambda it is skipped
# when JAVA_TOOL_OPTIONS sets the JIT, because the command line would override it.
# C1 has no SHA intrinsics, so hashing-heavy functions may want to opt out.
jit="-XX:TieredStopAtLevel=1"
for option in $JAVA_TOOL_OPTIONS; do
	case "$option" in
	-XX:*Tiered*) jit="" ;;
	esac
done

exec java $jit -jar src/function/kotlin-runtime-1.0.0.jar
