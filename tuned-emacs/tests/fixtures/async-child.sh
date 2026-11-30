#!/bin/sh
# A child driven by its parent: one command per line on standard input.
# Started with :keep-input t, the tests decide exactly when it writes,
# exits or misbehaves.  Keep this in step with tests/tuned-async-test-kit.el.

while IFS= read -r line; do
    case $line in
        "out "*)      printf '%s\n' "${line#out }" ;;
        "raw "*)      printf '%s' "${line#raw }" ;;
        "bytes "*)    head -c "${line#bytes }" /dev/zero | tr '\0' x ;;
        "err "*)      printf '%s\n' "${line#err }" >&2 ;;
        "sleep "*)    sleep "${line#sleep }" ;;
        closeout)     exec 1>&- ;;
        spawn)        sleep 300 & echo "grandchild $!" ;;
        ignore-term)  trap '' TERM ;;
        "exit "*)     exit "${line#exit }" ;;
    esac
done
