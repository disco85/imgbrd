#!/usr/bin/env bash
set -e

echo "Building PureScript..."
spago build

echo "Bundling minified JavaScript..."

spago bundle \
  --bundle-type app \
  --platform browser \
  --outfile index.js \
  --minify
  
echo "Build completed!"
