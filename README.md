# reflex-tutorial

[![nix][status-nix-png]][status-nix]

 This repository is a playground for me to learn FRP in Haskell with [reflex]. 
 It is based on this [tutorial].

Additionally, it also showcase:

- how to integrate and use [tailwindcss] with [reflex]
- how to [call Javascript from Haskell](./frontend/src/Javascript.hs)
- how to access the [local storage](./frontend/src/LocalStorage.hs) from 
  Haskell
- a simple [Tic Tac Toe game](./frontend/src/TicTacToe.hs)

# Getting started

The app is a fully client-side single-page app compiled to WebAssembly with the 
GHC WebAssembly backend. The toolchain is provided by a Nix flake wrapping 
[ghc-wasm-meta].

## Dev workflow - native GHC for fast iteration

The default shell uses a native GHC toolchain with [jsaddle-warp] to run the 
app in the browser without a WebAssembly compile step. [ghcid] reloads it when 
any file is changed:

```bash
$ nix develop .#native
$ just native-dev
```

Then open `http://localhost:3000` in Chrome to see the app in action (this 
doesn't work with Firefox). Reload the page after a change.

## Dev workflow - WebAssembly

To test the web app compiled to WebAssembly:

```bash
$ nix develop .#wasm
$ just wasm-run
```

This builds the CSS, compiles the frontend to WebAssembly and starts a server 
at `http://localhost:3000`.

## Nix build

```bash
$ nix build
```

Produces an optimised, self-contained web app in `result/`. From the `.#wasm` 
shell, serve it with:

```bash
$ node serve.mjs result
```

[ghc-wasm-meta]: https://gitlab.haskell.org/ghc/ghc-wasm-meta
[ghcid]: https://github.com/ndmitchell/ghcid
[jsaddle-warp]: https://hackage.haskell.org/package/jsaddle-warp
[obelisk]: https://github.com/obsidiansystems/obelisk
[reflex]: https://reflex-frp.org/
[status-nix-png]: https://github.com/jecaro/reflex-tutorial/workflows/nix/badge.svg
[status-nix]: https://github.com/jecaro/reflex-tutorial/actions/workflows/nix-build.yml
[tailwindcss]: https://tailwindcss.com/
[tutorial]: https://reflex-frp.org/tutorial
