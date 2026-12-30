# Bayside Bash

A short top-down shooter, made as a birthday gift for the user's brother (birthday
11 January). Aliens have taken the road; he walks from his house to his parents',
freeing his family one stage at a time. "Get Off Our Road" was the working title.
He plays games, so it needs real challenge; he'll play on an iPhone 17, held upright.

## The spec

The design lives in a Claude Doc, "Get Off Our Road: design docs"
(https://claude.ai/artifact/5QjvL3LJVYELDafW57r1jT), with tabs Design, Mechanics,
Art style, Tech approach and Lessons. Read it with the Claude Docs tools. Mechanics
is the authority on rules and numbers. `docs/status.md` says what is built and where
the code differs from the doc.

## Stack

- Elm 0.19.1 for all rules, state and screens; `joakin/elm-canvas` for drawing.
- A thin JS layer (`js/`) for Web Audio, vibration and localStorage (settings, stage reached), talking through ports.
- Vite with `vite-plugin-elm` and `vite-plugin-pwa`; deployed to GitHub Pages from `main` (the workflow only builds; run `npm test` before pushing).
- Placeholder art from `art/gen/sprites.py` (Pillow), written to `public/sprites/`.

## Rules for this codebase

- `src/Sim/` is pure: `Sim.Step.step : Input -> GameState -> ( GameState, List GameEvent )`,
  60 steps a second, random state inside the state. Effects (`Fx`) and sound (`Sound`)
  only react to events.
- JavaScript never decides anything.
- Every tunable number lives in `content/*.json`; never hard-code one in Elm.
- 192 x 400 canvas, integer scaling, nearest-neighbour, sprites on whole pixels.
- Three reserved colours: alien bullets pink `#FF3D8B`, goo and his shots acid green
  `#A6F23C`, bottles cyan `#3FD9FF`. Nothing else may use them. Street colours stay muted.
- Upright scenery is solid and outlined; anything walkable is drawn flat.
- No accounts, servers, analytics or network calls. The game can't be lost.
- Privacy: the design asks for a private repo, but it is public for now; the Pages site is public to anyone with the link either way.
  Family appear by initial only (J, C, A); no house numbers, plates or full addresses.

## Working here

- `nix develop`, then `npm ci --ignore-scripts` (on arm64 link nix's elm into
  `node_modules/.bin`), `npx vite` to play, `npx elm-test` to test,
  `python art/gen/sprites.py` after changing the art or `content/stage1.json`
  (it also runs `art/gen/ending.py` for the house, the room and the family).
- URL switches: `?debug` enables debug keys (0 to 4 set hits, i invincible, h hitboxes,
  m slow motion, g aim help, b stepping back, n next checkpoint, s next stage, e the ending); `?aim=off`,
  `?back=off`, `?shake=off`; `?test=bullets` runs the 60-second bullet test.
