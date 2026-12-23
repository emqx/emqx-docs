#!/bin/bash
set -euo pipefail

## this script is to run a docker container to
## 1. render the markdown files for vuepress
## 2. serve the rendered HTML pages in a vuepress site
##
## It takes one argument as the listener port number the
## port number which defaults to 8080

PRODUCT="${1:-ce}" # ce or ee
HOST_PORT="${2:-8080}"
## FIXME: the preview container will print docs link to stdout
## but it is not the host port with `localhost`
## i.e.
## use command `./preview.sh ee 8081`
## but the container printed inner local address:
## ```
##  vitepress v1.0.0-alpha.75
##
##  ➜  Local:   http://localhost:8080/
##  ➜  Network: http://172.17.0.2:8080/
## ```
CONTAINER_NAME="emqx-doc-preview-${PRODUCT}"

THIS_DIR="$(cd "$(dirname "$(readlink "$0" || echo "$0")")"; pwd -P)"

# Expand shared sections in a disposable copy, just as the deployment build does.
PREVIEW_DIR="$(mktemp -d /tmp/emqx-doc-preview.XXXXXX)"
trap 'rm -rf -- "$PREVIEW_DIR"' EXIT

cp -R "$THIS_DIR/en_US" "$THIS_DIR/zh_CN" "$PREVIEW_DIR/"
cp "$THIS_DIR/dir.yaml" "$THIS_DIR/current-version.env" "$PREVIEW_DIR/"
if [[ -f "$THIS_DIR/nav.yaml" ]]; then
    cp "$THIS_DIR/nav.yaml" "$PREVIEW_DIR/"
fi
if [[ -d "$THIS_DIR/ja_JP" ]]; then
    ln -s "$THIS_DIR/ja_JP" "$PREVIEW_DIR/ja_JP"
fi

for lang in en_US zh_CN; do
    python3 "$THIS_DIR/.github/scripts/expand_shared_sections.py" --root "$PREVIEW_DIR/$lang" --in-place
done

(
    cd "$PREVIEW_DIR"
    python3 "$THIS_DIR/gen.py" ce > directory.json
)

docker rm "$CONTAINER_NAME" > /dev/null 2>&1 || true

docker run --rm -p ${HOST_PORT}:8080 -it --name "$CONTAINER_NAME" \
    -v "$PREVIEW_DIR"/directory.json:/app/docs/.vitepress/config/directory.json \
    -v "$PREVIEW_DIR"/en_US:/app/docs/en/emqx/latest \
    -v "$PREVIEW_DIR"/zh_CN:/app/docs/zh/emqx/latest \
    -v "$THIS_DIR"/hocon:/app/docs/.vitepress/public/api \
    -e DOCS_TYPE=emqx \
    -e VERSION=latest \
    -e HOCON=true \
ghcr.io/emqx/docs-emqx-com-next:latest
