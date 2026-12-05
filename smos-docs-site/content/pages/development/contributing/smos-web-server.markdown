---
title: Web Server
description: How to contribute to the Smos Web Server
---

## Setting up a feedback loop

To run the web server tests, you can use cabal:

```
$ nix develop
nix $ cabal test smos-web-server
```

To run the server itself, so you can try things in the browser, you can use `feedback`:

```
$ nix develop
nix $ feedback web-server
```
