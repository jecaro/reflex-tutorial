default: native-dev

css:
    ./static/build-css.sh

native-dev: css
    ghcid \
        --allow-eval \
        --outputfile=frontend/errors.err \
        --command='cabal --project-dir=frontend --enable-multi-repl repl exe:frontend lib:frontend' \
        --test='Main.main'

clean:
    rm -rf frontend/dist-newstyle
    rm -rf static/out
