# needs the PureScript shell (direnv, or `nix develop .#frontend`);
# without it, from the clutter directory: nix run .#bundle
bundle:
	spago build --output output-es && purs-backend-es bundle-app --main Main --minify --no-build --to ./index.js

build:
	spago build

# old name of bundle
run: bundle

.PHONY: bundle build run
