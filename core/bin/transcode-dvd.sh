#!/usr/bin/env bash

set -euo pipefail

usage() {
    cat <<'EOF'
Usage: transcode-dvd.sh DVD_SOURCE [OUTPUT.mkv|OUTPUT.mp4]

Encode a DVD rip, DVD directory, ISO, or disc to 10-bit H.265 (RF 17, slow).
The default output is INPUT.h265.mkv with selectable subtitles and audio
passthrough where supported. Use an .mp4 output for MP4 with AAC fallback
and limited subtitle support.

Optional environment variables:
  DVD_TRANSCODE_AUDIO_LANGS     Comma-separated list of audio languages (default: all)
  DVD_TRANSCODE_SUBTITLE_LANGS  Comma-separated list of subtitle languages (default: all)
  DVD_TRANSCODE_CHAPTERS        Chapter range to transcode (e.g. 1-4)
  DVD_TRANSCODE_EXTRA_ARGS      Additional space-separated args for HandBrakeCLI

Examples:
  transcode-dvd.sh movie.mkv
  transcode-dvd.sh /path/to/dvd_source movie.mkv
  DVD_TRANSCODE_EXTRA_ARGS='--title 2' transcode-dvd.sh disc.iso episode.mkv
EOF
}

die() { printf 'Error: %s\n' "$*" >&2; exit 1; }

if [[ ${1:-} == "-h" || ${1:-} == "--help" ]]; then
    usage
    exit 0
fi

if (( $# < 1 || $# > 2 )); then
    usage >&2
    exit 2
fi

command -v HandBrakeCLI >/dev/null || die 'HandBrakeCLI is required.'

input=$1
[[ -f $input || -d $input || -b $input || -c $input ]] || die "Invalid DVD source: $input"

if (( $# == 2 )); then
    output=$2
else
    input_name=$(basename -- "$input")
    stem=${input_name%.*}
    output=$(dirname -- "$input")/${stem:-$input_name}.h265.mkv
fi

[[ -n ${output##*/} ]] || die "Expected an output file path: $output"
[[ ! -e $output && ! -L $output ]] || die "Output already exists: $output"
output_dir=$(dirname -- "$output")
[[ -d $output_dir ]] || die "Output directory does not exist: $output_dir"

container=av_mkv
audio_copy_mask=aac,ac3,eac3,truehd,dts,dtshd,mp2,mp3,opus,vorbis,flac,alac,pcm
audio_fallback=flac16
case $output in
    *.[Mm][Pp]4|*.[Mm]4[Vv])
        container=av_mp4
        audio_copy_mask=aac,ac3,eac3,mp3,alac
        audio_fallback=av_aac
        ;;
esac

work_dir=$(mktemp -d -- "$output_dir/.transcode.XXXXXX")
temporary=$work_dir/${output##*/}
trap 'rm -f -- "$temporary"; rmdir -- "$work_dir"' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

args=(
    --input "$input" --output "$temporary" --format "$container"
    --encoder x265_10bit --quality 17 --encoder-preset slow
    --encopts 'aq-mode=3:sao=0:deblock=-1,-1'
    --vfr --auto-anamorphic --crop-mode none --comb-detect --decomb
    --audio-lang-list "${DVD_TRANSCODE_AUDIO_LANGS:-any}" --all-audio
    --aencoder copy --audio-copy-mask "$audio_copy_mask" --audio-fallback "$audio_fallback" --keep-aname
    --subtitle-lang-list "${DVD_TRANSCODE_SUBTITLE_LANGS:-any}" --all-subtitles --keep-subname
    --markers --keep-metadata
)
[[ $container != av_mkv ]] || args+=(--subtitle-burned=none)
[[ -z ${DVD_TRANSCODE_CHAPTERS:-} ]] || args+=(--chapters "$DVD_TRANSCODE_CHAPTERS")
if [[ -n ${DVD_TRANSCODE_EXTRA_ARGS:-} ]]; then
    read -r -a extra_args <<< "$DVD_TRANSCODE_EXTRA_ARGS"
    if [[ -n ${extra_args[0]:-} ]]; then
        args+=("${extra_args[@]}")
    fi
fi

printf 'Encoding %s to %s\n' "$input" "$output"
HandBrakeCLI "${args[@]}"
[[ -s $temporary ]] || die "HandBrakeCLI did not create a video: $input"
mv -n -- "$temporary" "$output"
[[ ! -e $temporary ]] || die "Output already exists: $output"
