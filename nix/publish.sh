cd "$(git rev-parse --show-toplevel)"
site build

git add -u
git add -- _headers css favicon.svg files flake.lock flake.nix images index.html js nix posts site.cabal site.hs templates
if [[ -d pages ]]; then
  git add -- pages
fi
if ! git diff --cached --quiet; then
  git commit -m 'website update'
fi
git push origin master

cd _site
if [[ ! -e .git ]]; then
  git init --initial-branch=master
fi
if ! git remote get-url origin >/dev/null 2>&1; then
  git remote add origin https://github.com/eshrh/site
fi
git add -A
if ! git diff --cached --quiet; then
  git commit -m 'website update'
fi
git push --force origin master
