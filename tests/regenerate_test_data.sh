#!/bin/sh
set -ef

mydir=$(dirname "$0")
cd "$mydir"

echo Building MUSE2
cargo -q build

if [ "$1" = --patch ]; then
    shift 1
    patch_examples=$@
elif [ $# -gt 0 ]; then
    examples=$@
else
    examples=$(cargo -q run example list)
    patch_examples=$(cargo -q run example list --patch)
fi

failed=0

run_example() {
    example=$1
    shift 1  # allow for passing extra args

    echo Generating data for example: $example

    if ! env MUSE2_LOG_LEVEL=error MUSE2_USE_DEFAULT_SETTINGS=1 \
        cargo -q run example run -o "data/$example" "$example" \
        --overwrite --no-copy-input-files $@; then
        echo ERROR: Failed to run example "$example" > /dev/stderr
        failed=1
    fi
}

for example in $examples; do
    # We only need debug files for the simple model. These are checked by the regression tests,
    # so the model is run single-threaded to write them in a deterministic order.
    unset extra_args
    if [ "$example" = simple ]; then
        extra_args="--debug-model --threads 1"
    fi

    run_example "$example" $extra_args
done

for example in $patch_examples; do
    run_example "$example" --patch
done

exit $failed
