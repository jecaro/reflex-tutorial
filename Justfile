default: native-dev

css:
    ./static/build-css.sh

native-dev: css
    ghcid \
        --allow-eval \
        --outputfile=frontend/errors.err \
        --command='cabal --project-dir=frontend --enable-multi-repl repl exe:frontend lib:frontend' \
        --test='Main.main'

wasm-dev:
    ./frontend/build.sh

wasm-prod:
    ./frontend/build.sh -Oz

wasm-run: css wasm-dev
    node serve.mjs

clean:
    rm -rf frontend/dist-newstyle
    rm -rf frontend/dist
    rm -rf static/out
