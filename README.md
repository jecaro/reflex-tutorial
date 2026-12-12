# reflex-tutorial

This repository is a playground for me to learn FRP in Haskell with [reflex]. 
It is based on this [tutorial].

Additionally, it also showcase:

- how to integrate and use [tailwindcss] with [reflex]
- how to [call Javascript from Haskell](./frontend/src/Javascript.hs)
- how to access the [local storage](./frontend/src/LocalStorage.hs) from 
  Haskell
- a simple [Tic Tac Toe game](./frontend/src/TicTacToe.hs)

# Getting started

The toolchain is provided by a Nix flake. Open a shell with it:

```bash
$ nix develop
```

Run the web app with [jsaddle-warp]. [ghcid] reloads it when any file is 
changed:

```bash
$ just native-dev
```

Then open `http://localhost:3000` in Chrome to see the app in action (this 
doesn't work with Firefox). Reload the page after a change.

[ghcid]: https://github.com/ndmitchell/ghcid
[jsaddle-warp]: https://hackage.haskell.org/package/jsaddle-warp
[obelisk]: https://github.com/obsidiansystems/obelisk
[reflex]: https://reflex-frp.org/
[tailwindcss]: https://tailwindcss.com/
[tutorial]: https://reflex-frp.org/tutorial
