# Building and publishing the site

Run these commands from the repository root with Nix flakes enabled.

| Command | Result |
| --- | --- |
| `nix build` | Compile the Hakyll executable to `result/bin/site`. |
| `nix run .#site -- build` | Generate the website in `_site/`. |
| `nix run .#site -- watch --port 8001` | Rebuild when files change and serve the site at `http://localhost:8001`. |
| `nix run .#publish` | Build the site, commit and push source changes to `origin/master`, then commit and force-push the generated site. Run this from the source `master` branch. |
| `nix build .#meiseki -o result-font` | Build the four Meiseki Sans WOFF2 faces and copy their license into `result-font/`. |

After editing `nix/iosevka-meiseki-build-plans.toml`, run the font build and
copy its output into the site's assets with `cp result-font/iosevka-meiseki-sans-* files/`.
