#!/bin/bash

set -euo pipefail

cd "$(dirname "$0")"

EXPECTED_OTP=("27" "28" "29")
REPO_URL="https://github.com/jelly-beam/rebar3_ex_doc"

usage() {
    echo "Usage: $0 [VERSION]"
    echo "       $0 --release VERSION"
    echo
    echo "Generates the docs on each supported OTP version for inspection, from a"
    echo "fresh checkout of the tag vVERSION, or from the working tree if no version"
    echo "is given. With --release, then publishes that tag to Hex."
}

RELEASE=false
VERSION=""
for arg in "$@"; do
    case "$arg" in
        --release) RELEASE=true ;;
        -h | --help) usage; exit ;;
        -* | "") usage >&2; exit 1 ;;
        *)
            if [ -n "$VERSION" ]; then
                usage >&2
                exit 1
            fi
            VERSION="${arg#v}"
            ;;
    esac
done
if $RELEASE && [ -z "$VERSION" ]; then
    echo "Error: --release needs a version corresponding to a tag." >&2
    exit 1
fi

WORK="${PWD}/_release"
PLUGIN="${WORK}/plugin"
SOURCE="$PWD"

export ERL_CRASH_DUMP=/dev/null

# Runs a command without the user's global rebar3 config and plugins, which may
# be compiled for another OTP version.
isolated() {
    REBAR_GLOBAL_CONFIG_DIR="${WORK}/config" REBAR_CACHE_DIR="${WORK}/cache" "$@"
}

yes_or_exit() {
    local yn
    while true; do
        read -r -p "$1 [yes/no] " yn
        case $yn in
            [Yy][Ee][Ss]) return ;;
            [Nn][Oo]) echo "Ok, bye bye!"; exit ;;
            *) echo "Please answer 'yes' or 'no'." ;;
        esac
    done
}

# The tag is checked out in a clone, which leaves the working tree alone.
checkout_tag() {
    local tag="v${VERSION}" vsn
    SOURCE="${WORK}/source"
    echo "Checking out ${tag} from ${REPO_URL} ..."
    git clone -q --no-checkout "$REPO_URL" "$SOURCE"
    if ! git -C "$SOURCE" checkout -q "refs/tags/${tag}"; then
        echo "Error: could not check out the tag ${tag}." >&2
        exit 1
    fi
    vsn=$(sed -n 's/.*{vsn, *"\([^"]*\)"}.*/\1/p' "${SOURCE}/src/rebar3_ex_doc.app.src")
    if [ "$vsn" != "$VERSION" ]; then
        echo "Error: the version in rebar3_ex_doc.app.src at ${tag} is ${vsn}." >&2
        exit 1
    fi
}

copy_source() {
    mkdir -p "$1"
    (
        cd "$SOURCE"
        git ls-files -z --cached --others --exclude-standard -- . ':!examples' |
            while IFS= read -r -d '' file; do
                if [ -e "$file" ]; then printf '%s\0' "$file"; fi
            done | xargs -0 tar cf -
    ) | tar xf - -C "$1"
}

fetch_ex_doc() {
    local otp=$1
    local url="https://github.com/elixir-lang/ex_doc/releases/download/${EX_DOC_VER}"
    echo "Fetching ex_doc ${EX_DOC_VER} escript from GitHub for OTP ${otp} ..."
    (
        cd "${PLUGIN}/priv"
        curl -fsSL -O "${url}/ex_doc_otp_${otp}"
        curl -fsSL -O "${url}/ex-doc-otp-${otp}.sha256sum"
        sha256sum -c "ex-doc-otp-${otp}.sha256sum"
        chmod +x "ex_doc_otp_${otp}"
    )
}

find_otp() {
    local var="OTP_$1"
    if [ -n "${!var:-}" ]; then
        echo "${!var}"
    else
        mise where "erlang@$1" 2>/dev/null
    fi
}

find_rebar3() {
    local candidate
    while IFS= read -r candidate; do
        if (cd "${WORK}/config" && isolated "$candidate" version) </dev/null >/dev/null 2>&1; then
            echo "$candidate"
            return 0
        fi
    done < <(if [ -n "${REBAR3:-}" ]; then echo "$REBAR3"; else type -ap rebar3; fi)
    return 1
}

generate_docs() {
    local otp=$1 root rebar3 running
    local project="${WORK}/${otp}" log="${WORK}/${otp}.log"

    if ! root=$(find_otp "$otp") || [ ! -x "${root}/bin/erl" ]; then
        RESULT="not installed (try 'mise install erlang@${otp}', or set OTP_${otp})"
        return 1
    fi

    local PATH="${root}/bin:${PATH}"
    running=$(erl -noinput -eval 'io:put_chars(erlang:system_info(otp_release)), halt().')
    if [ "$running" != "$otp" ]; then
        RESULT="${root} is OTP ${running}"
        return 1
    fi

    if ! rebar3=$(find_rebar3); then
        RESULT="found no rebar3 that starts on OTP ${otp} (set REBAR3)"
        return 1
    fi

    echo "Generating docs with OTP ${otp} (${root}) and ${rebar3} ..."

    # Without the checkout, rebar3 would use the previous release from Hex rather
    # than the plugin and escripts that are being tested.
    copy_source "$project"
    mkdir -p "${project}/_checkouts"
    ln -s "$PLUGIN" "${project}/_checkouts/rebar3_ex_doc"

    if ! (cd "$project" && DIAGNOSTIC=1 isolated "$rebar3" ex_doc) </dev/null >"$log" 2>&1; then
        grep -F -A 5 '** (' "$log" || tail -n 20 "$log"
        RESULT="rebar3 ex_doc failed, see ${log}"
        return 1
    fi

    # The plugin falls back to an escript for an older OTP version if it does
    # not find the right one, so make sure that did not happen.
    if ! grep -q "checkouts/rebar3_ex_doc/priv/ex_doc_otp_${otp} " "$log"; then
        RESULT="ex_doc_otp_${otp} was not the escript used, see ${log}"
        return 1
    fi

    if ! grep -qF "content=\"ExDoc ${EX_DOC_VER}\"" "${project}/doc/readme.html"; then
        RESULT="docs were not generated by ex_doc ${EX_DOC_VER}, see ${project}/doc"
        return 1
    fi

    RESULT="${project}/doc/index.html"
}

# Publishes from the directory the docs were tested in, so that the docs on Hex
# are generated by the new plugin too.
publish() {
    local otp=$1 root rebar3
    local project="${WORK}/${otp}"
    root=$(find_otp "$otp")
    local PATH="${root}/bin:${PATH}"
    rebar3=$(find_rebar3)

    rm -rf "${project}/priv"
    cp -R "${PLUGIN}/priv" "${project}/priv"

    echo
    echo "rebar3 will warn about the _checkouts directory, which is expected."
    (cd "$project" && "$rebar3" hex publish)
}

rm -rf "$WORK"
mkdir -p "${WORK}/config" "${WORK}/cache"
if [ -n "$VERSION" ]; then
    checkout_tag
fi
EX_DOC_VER="v$(grep -m1 "@ex_doc_version" "${SOURCE}/mix.exs" | awk '{print $2}' | tr -d '"')"
copy_source "$PLUGIN"
mkdir -p "${PLUGIN}/priv"

for OTP_VER in "${EXPECTED_OTP[@]}"; do
    fetch_ex_doc "$OTP_VER"
done

DOCS=()
SUMMARY=()
STATUS=0
for OTP_VER in "${EXPECTED_OTP[@]}"; do
    echo
    if generate_docs "$OTP_VER"; then
        DOCS+=("$RESULT")
        SUMMARY+=("OTP ${OTP_VER}: ok      ${RESULT}")
    else
        STATUS=1
        SUMMARY+=("OTP ${OTP_VER}: FAILED  ${RESULT}")
    fi
done

echo
echo "rebar3_ex_doc ${VERSION:-(working tree)}, ex_doc ${EX_DOC_VER}"
printf '%s\n' "${SUMMARY[@]}"

if [ ${#DOCS[@]} -gt 0 ] && [ -t 0 ]; then
    echo
    read -r -p "Open up the documentation? [yes/no] " yn
    if [ "$yn" == "yes" ]; then
        open "${DOCS[@]}"
    fi
fi

if ! $RELEASE; then
    exit $STATUS
fi

if [ $STATUS -ne 0 ]; then
    echo "Not publishing, since not every OTP version succeeded." >&2
    exit $STATUS
fi

echo
yes_or_exit "Did everything look ok?"
publish "${EXPECTED_OTP[${#EXPECTED_OTP[@]} - 1]}"
