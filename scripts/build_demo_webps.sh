#!/usr/bin/env bash
# Build the short looping animated WebP demos used inline in the READMEs.
# Requires ffmpeg with the libwebp_anim encoder.
set -euo pipefail

cd "$(dirname "$0")/.."

encode() {
    local name="$1" start="$2" end="$3"
    for locale in en zh-CN; do
        local src="docs/videos/${name}.${locale}.mp4"
        local dst="docs/videos/${name}.${locale}.webp"
        ffmpeg -hide_banner -loglevel error -y \
            -ss "$start" -to "$end" -i "$src" \
            -an -vf "fps=15,scale=960:540:flags=lanczos" \
            -c:v libwebp_anim -lossless 0 -q:v 45 -compression_level 6 -loop 0 \
            "$dst"
    done
}

encode rewind 32 50
encode turbo 12 30
encode playback-speed 20 38
