#!/usr/bin/env bash
set -e

echo "Building PureScript..."
spago build

echo "Bundling the server..."

npx esbuild index.js \
  --bundle \
  --platform=node \
  --format=cjs \
  --outfile=dist/server.cjs

if [[ "${WINDOWS+x}" = x ]]; then
  SEA_CONFIG=sea-config-windows.json
else
  SEA_CONFIG=sea-config.json
fi

node --build-sea "$SEA_CONFIG"

if [[ "${RELEASE+x}" = x ]]; then
  upx imgbrd
fi

echo "Build completed!"