src := shell("cabal list-bin tenpo:tenpo-plugin")

build: && install-plugin
    cabal build tenpo

[linux]
install-plugin:
    cp {{src}} ./godot/bin/linux

# Also bundles the libraries the plugin needs, and signs them.
[macos]
install-plugin:
    ./scripts/bundle-macos.sh {{src}} ./godot/bin/macos

# Godot of nixpkgs crashes on macOS with the default Metal renderer.
renderer := if os() == "macos" { "--rendering-driver opengl3" } else { "" }

run: build
	godot --path ./godot {{renderer}}

editor: build
  godot --path ./godot --editor {{renderer}}

# Import the project, which is required once after a fresh checkout.
# Without the extension list, Godot crashes on the first import of a project
# whose extension registers a class (godotengine/godot#111645).
import: build
    mkdir -p ./godot/.godot
    echo 'res://tenpo.gdextension' > ./godot/.godot/extension_list.cfg
    godot --headless --path ./godot --import

# Build a distributable Linux x86_64 game into ./dist-game
dist:
    podman build -t echo-hello-dist ./Containerfile
    rm -rf ./dist-game
    mkdir ./dist-game
    podman run --rm -v "{{justfile_directory()}}/../..:/repo:ro" -v "{{justfile_directory()}}/dist-game:/out" echo-hello-dist

clean:
    rm --force godot/bin/linux/*.so
    rm --force godot/bin/macos/*.dylib
