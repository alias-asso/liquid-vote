# Liquid vote

TODO

## Why this toolstack?

The backend is written in OCaml because:
- it's easier to write correct programs in OCaml (and correctness is the most
  important properties of a voting program);
- the toolstack around OCaml is modern (not like you Haskell ;p );
- it's fast;
- it's taught in France as the default functional language;
- no runtime crashes.

The frontend is written in Elm because:
- no runtime crashes;
- it's easier to write correct programs in Elm than in JS;
- it's faster and smaller than React, Vue and Svelte;
- it's a functional language, thus the idioms used in the backend stays true.

The crypto part in the frontend is written in OCaml and compiled to WASM
because:
- it's faster than JS ones;
- it shares the same interface as the backend, which may reduce bugs.
