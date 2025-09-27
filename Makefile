default: build

SHELL := /usr/bin/env bash

clean:
	rm public/main.js
	rm kennisgraaf.xdc || true
	rm -rf xdc-build || true

distclean: clean
	rm -Rf elm-stuff

production:
	elm make --optimize src/Main.elm --output public/main.js

build:
	elm make src/Main.elm --output public/main.js

serve: build
	(cd public && elm reactor)

xdc-build: build
	mkdir -p xdc-build
	cp xdc/manifest.toml xdc/icon.png xdc-build
	cp -r public/* xdc-build
	(cd xdc-build && zip -9 --recurse-paths - *) > kennisgraaf.xdc 
	rm -rf xdc-build

xdc-serve: xdc-build
	webxdc-dev run kennisgraaf.xdc
