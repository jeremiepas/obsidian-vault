# obsidian-vault

[![CI](https://github.com/jeremiepas/obsidian-vault/actions/workflows/ci.yml/badge.svg)](https://github.com/jeremiepas/obsidian-vault/actions/workflows/ci.yml)
[![Hackage](https://img.shields.io/hackage/v/obsidian-vault.svg)](https://hackage.haskell.org/package/obsidian-vault)
[![hackage.avionix](https://img.shields.io/endpoint?url=https%3A%2F%2Fgithub.com%2Fjeremiepas%2Fobsidian-vault%2Freleases%2Flatest%2Fdownload%2Fhackage-avionix.json)](https://hackage.avionix.space/package/obsidian-vault)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE)

Read and write Obsidian vault files: front-matter, sections, wikilinks and JSON Canvas.

## Use it

Add the package to the `build-depends` of your cabal file:

```cabal
build-depends: obsidian-vault ^>=0.1
```

## Example

```haskell
import Obsidian.Canvas (canvasNodeId, canvasNodes, parseCanvas)
import Obsidian.Markdown (documentText, parseDocument, tags, wikiLinks)

main :: IO ()
main = do
  case parseDocument "---\nname: Note\n---\n\nSee [[Other]] #todo\n" of
    Right doc -> do
      print (wikiLinks (documentText doc)) -- ["Other"]
      print (tags (documentText doc))      -- ["todo"]
    Left problem -> putStrLn (show problem)

  case parseCanvas "{\"nodes\": [], \"edges\": []}" of
    Right canvas -> print (map canvasNodeId (canvasNodes canvas)) -- []
    Left problem -> putStrLn (show problem)
```

## Build and test

The compiler and cabal are pinned with [devenv](https://devenv.sh):

```bash
devenv shell -- lib-ci      # build, tests, cabal check, docs, and a build from the source tarball
devenv shell -- lib-test    # the tests only
```

Without devenv, a GHC listed in `tested-with` and `cabal test` are enough.

## Versions and releases

Versions follow the [Package Versioning Policy](https://pvp.haskell.org). Each release is a tag
`v<version>`, a GitHub release with the source tarball, and the same tarball on
[Hackage](https://hackage.haskell.org/package/obsidian-vault). See [CHANGELOG.md](CHANGELOG.md).

## Contributing

Issues and pull requests are welcome: see [CONTRIBUTING.md](CONTRIBUTING.md). To report a
vulnerability, see [SECURITY.md](SECURITY.md).

## License

[MIT](LICENSE)
