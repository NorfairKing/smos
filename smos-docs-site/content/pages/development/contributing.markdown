---
title: Contributing
description: An contribution guide for developers that are new to the smos project
---


1. Clone the repository:

   ```
   $ git clone git@github.com:NorfairKing/smos.git --recursive
   ```

   If you've already cloned the repository but forgot about the `--recursive` flag, you can run this:

   ```
   $ git submodule update --init --recursive
   ```

1. We use Nix for CI and deployment.
   Make sure you can run `nix develop`.
   This also ensures that the pre-commit hooks are installed.
1. We use cabal, inside `nix develop`, for development.
   Make sure you can run `cabal test smos` in that shell.
   To build `smos-server`, you will first need to generate the Stripe client with `./scripts/generate-stripe.sh`.
1. Checkout the `development` branch:

   ```
   $ git checkout development
   ```

1. Enter the nix shell

   ```
   $ nix develop
   ```

1. Set up your feedback loop.
   When developing in a single smos package, you can use

   ```
   nix $ cabal test <thepackage>
   ```

   When developing accross multiple smos packages, you can use

   ```
   nix $ cabal test all
   ```

   Some feedback loops are provided, as you should have seen when you ran `nix develop`.
   You may want to check if those fit your needs first.

1. Optionally: Set up a local hoogle server to look up code documentation for smos or its dependencies:

   ```
   nix $ hoogle serve --local
   ```

1. Make your changes.

1. Make sure the following commands succeeds locally:

   ```
   nix $ cabal build all --enable-tests --enable-benchmarks
   nix $ cabal test all
   ```

1. Make sure `nix flake check` succeeds locally.

1. Create a pull request with `NorfairKing/development` as the base.
