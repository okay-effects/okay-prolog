# Releasing

Releases are a Maven repository on GitHub Pages: the `gh-pages` branch, its `maven/` directory, served at
https://okay-effects.github.io/okay-prolog/maven. While nobody but us uses it, a change is REPUBLISHED under the
current number (0.1.0), the tag moved; a new number only when someone else depends on it.

1. Everything green with no local copies, the modules released (`qwen` wants okay-inlay, which is on no repository):
   `I=$(mktemp -d)/; sbt -mem 4096 -Divy.home=$I -Dsbt.ivy.home=$I clean coreJVM/test coreNative/test llmJVM/test …`.
   After a `clean` only: sbt keeps the libraries it chose before. 1 GB is too little for the native builds.
2. `ThisBuild / version` without `-SNAPSHOT`; committed, tagged (`git tag -f v0.1.0`).
3. `rm -rf target/pages-maven && sbt publish` (both platforms).
4. Onto `gh-pages`, under `maven/`:

   ```sh
   git worktree add /tmp/okay-prolog-pages gh-pages   # the first time: git worktree add --orphan -b gh-pages …
   mkdir -p /tmp/okay-prolog-pages/maven && rsync -ac target/pages-maven/ /tmp/okay-prolog-pages/maven/
   touch /tmp/okay-prolog-pages/.nojekyll
   git -C /tmp/okay-prolog-pages add -A && git -C /tmp/okay-prolog-pages commit -m "release 0.1.0"
   git -C /tmp/okay-prolog-pages push origin gh-pages && git worktree remove /tmp/okay-prolog-pages
   git push -f origin v0.1.0
   ```

5. A user that had the old jars clears them (and any `~/.ivy2/local/io.github.okay-effects/okay-prolog*`, which win): `rm -rf ~/Library/Caches/Coursier/v1/https/okay-effects.github.io/okay-prolog`.
