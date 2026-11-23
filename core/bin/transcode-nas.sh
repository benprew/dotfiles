#!/usr/bin/env bash

set -euo pipefail

usage() {
    cat <<'EOF'
Usage: transcode-nas.sh list
       transcode-nas.sh transcode DIRECTORY_OR_MKV [...]

List available MKVs recursively, or copy and transcode selected NAS-relative
directories and files to 10-bit H.265 MKVs. Quote paths that contain spaces.

Examples:
  transcode-nas.sh list
  transcode-nas.sh transcode dune_1983 XFilesS2D1
  transcode-nas.sh transcode 'LongFamilyReunion/title00.mkv'

Environment:
  NAS_HOST        SSH destination (default: ben@nas)
  NAS_MKV_DIR     Absolute remote directory (default: /mnt/nas/tmp/mkvs)
  MKV_DIR         Local source cache (default: ./mkvs)
  TRANSCODE_DIR   Local MKV output directory (default: ./transcoded)
  MP4_DIR         Write MP4s here when TRANSCODE_DIR is unset
  TRANSCODE_DVD   Transcoder executable (default: sibling transcode-dvd.sh)

Requires ssh and rsync on this machine, and find and rsync on the NAS.
Keeps local source MKVs and preserves relative paths. Existing outputs are skipped.
Transfers can be resumed by rerunning. Transcodes use temporary output files
so failed conversions are retried. DVD_TRANSCODE_* settings are passed through.
EOF
}

die() { echo "Error: $*" >&2; exit 1; }

case ${1:-} in
    -h|--help) usage; exit 0 ;;
    list) [[ $# == 1 ]] || { usage >&2; exit 2; } ;;
    transcode) [[ $# -ge 2 ]] || { usage >&2; exit 2; } ;;
    *) usage >&2; exit 2 ;;
esac

host=${NAS_HOST:-ben@nas}
remote_root=${NAS_MKV_DIR:-/mnt/nas/tmp/mkvs}
[[ $remote_root == /* ]] || die 'NAS_MKV_DIR must be absolute.'
[[ $host != -* ]] || die 'NAS_HOST must not start with a dash.'
command -v ssh >/dev/null || die 'ssh is required.'

# Quote the directory for the shell on the NAS.
shell_quote() {
    local escaped_quote="'\\''"
    printf "'%s'" "${1//\'/$escaped_quote}"
}

listing=$(mktemp)
trap 'rm -f -- "$listing"' EXIT
# shellcheck disable=SC2029
ssh "$host" "cd $(shell_quote "$remote_root") && find . -type f -iname '*.mkv' -print0" > "$listing"

if [[ $1 == list ]]; then
    while IFS= read -r -d '' file; do
        printf '%s\n' "${file#./}"
    done < "$listing"
    exit 0
fi
shift

command -v rsync >/dev/null || die 'rsync is required.'
script_dir=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
transcoder=${TRANSCODE_DVD:-$script_dir/transcode-dvd.sh}
command -v "$transcoder" >/dev/null || die "Transcoder not found: $transcoder"
mkv_dir=${MKV_DIR:-./mkvs}
transcode_dir=${TRANSCODE_DIR:-./transcoded}
selected=()
for selection in "$@"; do
    selection=${selection%/}
    selection=${selection#./}
    [[ -n $selection && $selection != /* && /$selection/ != */../* ]] || die "Expected a NAS-relative path: $selection"
    matched=false
    while IFS= read -r -d '' file; do
        relative=${file#./}
        if [[ $relative == "$selection" || $relative == "$selection/"* || $selection == . ]]; then
            selected+=("$relative")
            matched=true
        fi
    done < "$listing"
    $matched || die "No MKVs found for: $selection (use 'list' to see available files)"
done

for relative in "${selected[@]}"; do
    input=$mkv_dir/$relative
    output=$transcode_dir/$relative
    if [[ -z ${TRANSCODE_DIR:-} && -n ${MP4_DIR:-} ]]; then
        output=$MP4_DIR/${relative%.*}.mp4
    fi
    if [[ -e $output || -L $output ]]; then
        printf 'Skipping existing output: %s\n' "$output"
        continue
    fi
    input_dir=${input%/*}
    output_dir=${output%/*}
    mkdir -p -- "$input_dir" "$output_dir"
    printf 'Copying: %s\n' "$relative"
    # Send the file name in the rsync file list.
    printf '%s\0' "${remote_root%/}/$relative" | rsync -t --from0 --files-from=- --no-relative \
        --partial-dir=.rsync-partial --progress -- "$host:/" "$input_dir/"
    (
        work_dir=$(mktemp -d -- "$output_dir/.transcode.XXXXXX")
        temporary=$work_dir/${output##*/}
        trap 'rm -f -- "$temporary"; rmdir -- "$work_dir"' EXIT
        "$transcoder" "$input" "$temporary" || die "Transcode failed: $relative"
        [[ -s $temporary ]] || die "Transcoder did not create a video: $relative"
        mv -n -- "$temporary" "$output"
    )
done
