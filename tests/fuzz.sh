#!/usr/bin/env bash
set -euo pipefail

usage() {
    printf '%s\n' 'Usage: fuzz [--jobs N] [--actions N] [--seed S] [--replay TRACE] [--out DIR]' \
        'With --replay, --actions N adds N generated actions (default 0). The timeout counts both.'
}

fail() {
    printf 'fuzz: %s\n' "$*" >&2
    exit 2
}

jobs=1
actions=
seed=$(date +%s)
replay=
out=./fuzz-out
while (($#)); do
    case $1 in
        --help) usage; exit 0 ;;
        --jobs|--actions|--seed|--replay|--out)
            (($# >= 2)) || fail "$1 requires a value"
            [[ -n $2 ]] || fail "$1 requires a non-empty value"
            case $1 in
                --jobs) jobs=$2 ;;
                --actions) actions=$2 ;;
                --seed) seed=$2 ;;
                --replay) replay=$2 ;;
                --out) out=$2 ;;
            esac
            shift 2 ;;
        *) usage >&2; fail "unknown option: $1" ;;
    esac
done
[[ $jobs =~ ^[1-9][0-9]*$ ]] || fail "invalid job count: $jobs"
replay_args=()
trace_actions=0
if [[ -n $replay ]]; then
    actions=${actions:-0}
    replay=$(realpath -e -- "$replay")
    [[ -f $replay && -r $replay ]] || fail "cannot read trace: $replay"
    replay_args=(--ro-bind "$replay" /tmp/fuzz-replay --setenv FUZZ_REPLAY /tmp/fuzz-replay)
    # Count records, including a final line without a newline.
    lines=0
    while IFS= read -r line || [[ -n $line ]]; do
        if [[ $line =~ [^[:space:]] ]]; then lines=$((lines + 1)); fi
    done < "$replay"
    ((lines > 0)) || fail "empty trace: $replay"
    trace_actions=$((lines - 1))
else
    actions=${actions:-1000}
fi
# No leading zeros: shell arithmetic would read them as octal.
[[ $actions =~ ^(0|[1-9][0-9]*)$ ]] || fail "invalid action count: $actions"
[[ $seed =~ ^(0|[1-9][0-9]*)$ ]] || fail "invalid seed: $seed"
timeout_actions=$((trace_actions + actions))
# Generous: an action rarely takes a second, so only a hang reaches this.
seconds=$((2 * timeout_actions + 120))

mkdir -p -- "$out"
out=$(realpath -e -- "$out")

# Passed to the sandbox shell with declare -f.
# shellcheck disable=SC2329
run_emacs() {
    mkdir -m 700 "$XDG_RUNTIME_DIR"
    weston --backend=headless --socket=wayland-fuzz &
    for ((i = 0; i < 100; i++)); do
        if [[ -S $XDG_RUNTIME_DIR/wayland-fuzz ]]; then
            exec timeout --kill-after=5s "$FUZZ_TIMEOUT" "$FUZZ_EMACS" -l "$FUZZ_EL"
        fi
        sleep 0.05
    done
    echo "fuzz: Weston did not create its socket" >&2
    exit 2
}

run_seed() (
    exec bwrap --ro-bind / / --dev /dev --proc /proc \
        --tmpfs /tmp --tmpfs "$HOME" --tmpfs /run \
        --bind "$out/$1" /tmp/fuzz-out \
        --unshare-net --unshare-pid --die-with-parent --new-session --chdir /tmp \
        --clearenv --setenv PATH "$PATH" --setenv SHELL "$BASH" --setenv LANG C.UTF-8 \
        --setenv HOME "$HOME" --setenv XDG_STATE_HOME "$HOME/state" \
        --setenv XDG_RUNTIME_DIR /tmp/xdg --setenv WAYLAND_DISPLAY wayland-fuzz \
        --setenv GIT_CONFIG_NOSYSTEM 1 \
        --setenv FUZZ_EMACS "$FUZZ_EMACS" --setenv FUZZ_EL "$FUZZ_EL" \
        --setenv FUZZ_FIXTURES "$FUZZ_FIXTURES" --setenv FUZZ_OUT /tmp/fuzz-out \
        --setenv FUZZ_SEED "$1" --setenv FUZZ_ACTIONS "$actions" \
        --setenv FUZZ_TIMEOUT "$seconds" "${replay_args[@]}" \
        -- "$BASH" -euo pipefail -c "$(declare -f run_emacs); run_emacs"
)

run_and_record_status() {
    local status=0
    # Outlive a stop long enough to record it.  A handler, unlike an
    # ignored signal, does not pass to the sandbox, which still stops.
    trap : TERM
    run_seed "$1" || status=$?
    printf '%d\n' "$status" > "$out/$1/status"
    return "$status"
}

# Reserve all output directories before starting any child.  Do not overwrite a run.
seeds=()
pids=()
for ((i = 0; i < jobs; i++)); do
    seeds+=("$((seed + i))")
done
# Check every seed first, so a taken one leaves no empty directories behind.
for current in "${seeds[@]}"; do
    [[ ! -e $out/$current ]] || fail "output directory exists: $out/$current"
done
for current in "${seeds[@]}"; do
    mkdir -- "$out/$current" || fail "cannot reserve output directory: $out/$current"
done
for current in "${seeds[@]}"; do
    run_and_record_status "$current" > "$out/$current/run.log" 2>&1 &
    pids+=("$!")
done

result=0
declare -A hits=() last_seed=()
# The driver prints :signature as a Lisp string, with quotes and newlines escaped.
# Kind and signature together: one message can be two different findings.
signature_pattern='^\(:kind ([^ ]+ :signature "([^"\\]|\\.)*") '
for i in "${!seeds[@]}"; do
    current=${seeds[i]}
    dir=$out/$current
    status=0
    wait "${pids[i]}" || status=$?
    # timeout exits 124 when the deadline passes; 137 is any kill, such as OOM.
    if ((status == 124)); then
        printf 'Seed %s: timed out; last trace line: ' "$current" >&2
        if [[ -s $dir/trace.eld ]]; then
            tail -n 1 -- "$dir/trace.eld" >&2
        else
            printf '(no trace)\n' >&2
        fi
        result=1
    elif ((status > 1)) || [[ ! -f $dir/findings.eld ]]; then
        printf 'Seed %s: run failed (status %s); see %s/run.log\n' "$current" "$status" "$dir" >&2
        result=1
    fi

    count=0
    if [[ -f $dir/findings.eld ]]; then
        while IFS= read -r line; do
            count=$((count + 1))
            if [[ $line =~ $signature_pattern ]]; then
                signature=${BASH_REMATCH[1]}
                if [[ ${last_seed[$signature]-} != "$current" ]]; then
                    hits[$signature]=${hits[$signature]:+"${hits[$signature]}, "}$current
                    last_seed[$signature]=$current
                fi
            else
                printf 'Seed %s: invalid finding in %s/findings.eld\n' "$current" "$dir" >&2
                result=1
            fi
        done < "$dir/findings.eld"
    fi
    printf 'Seed %s: %s findings (%s)\n' "$current" "$count" "$dir"
    if ((count || status)); then result=1; fi
done

if ((${#hits[@]})); then
    printf '%s\n' "${!hits[@]}" | LC_ALL=C sort | while IFS= read -r signature; do
        printf '%s: %s\n' "$signature" "${hits[$signature]}"
    done
fi
exit "$result"
