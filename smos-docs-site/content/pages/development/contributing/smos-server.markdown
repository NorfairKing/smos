---
title: API Server
description: How to contribute to the Smos API Server
---

## Setting up a feedback loop

To run the server tests, you can use cabal:

```
$ nix develop
nix $ cabal test smos-server-gen
```

To contribute to the end-to-end tests, use this feedback loop:

```
$ nix develop
nix $ feedback server-e2e
```

