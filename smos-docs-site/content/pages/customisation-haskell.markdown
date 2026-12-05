---
title: Customisation in Haskell
description: Documentation for customising your Smos usage from Haskell like you do with Xmonad
---


### Disclaimer

Smos is available via a default build without any programming involved.
If you are looking to customise smos without writing any code, please see [the respective guide](/customisation-default)

## Your own smos

Smos is not a program as much as it is a library to write your own version of smos.
(This is a lot like the way [Xmonad](https://xmonad.org/) does things.)


### Set up a Haskell project

To customise Smos within Haskell for yourself, you will need to set up your own little Haskell project.
Smos and several of its dependencies are not on Hackage, so the easiest way to get them is with Nix.

#### Getting the smos dependency

Smos' flake provides an overlay, `overlays.x86_64-linux`, that adds `smos` and its dependencies to `haskellPackages`.
Note that this overlay expects the overlays of Smos' own dependencies to be applied as well, as Smos' `flake.nix` does.
Use the resulting `haskellPackages` to build a project with a `my-smos.cabal` file like this:

```
executable my-smos
  main-is: Main.hs
  build-depends: base, smos
```

#### Remaking the default smos

Write this in `Main.hs`:

``` haskell
module Main where

import Smos
import Smos.Default

main :: IO ()
main = smos defaultConfig
```

Build this with `haskellPackages.callCabal2nix "my-smos" ./. { }`.
Now you can start customising the configuration that you pass to the `smos` function to your heart's content.
If you are unsure where to start, you can have a look at [the default configuration](https://github.com/NorfairKing/smos/blob/master/smos/src/Smos/Default.hs).

Note: The `smos` function will also deal with flags, environment variables and configuration files. If you want to make your customisations without these features, you can use `smosWithoutRuntimeConfig` instead.
