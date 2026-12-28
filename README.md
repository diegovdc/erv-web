# Wilson Tunings Calculators

This is the web interface for the [Erv library](https://github.com/diegovdc/erv) which allows for calculations and other algorithmic treatments of some of [Erv Wilsons'](http://anaphoria.com/wilson.html) music scale theories.

### Embedding via `script` tag

```html
<!-- The html element where the calcuator will be embeded -->
<div id="wilson-tunings-calculator"></div>

<!-- The example uses v 1.0.1 as seen in this part `wilson-tunings-web@1.0.1`
     Please check https://unpkg.com/browse/wilson-tunings-web/ for other versions  -->
<script
  type="text/javascript"
  src="https://unpkg.com/wilson-tunings-web@1.0.1/umd/wilson-tunings-web.js"
></script>
<script>
  // Currently `view` can be "mos", "cps" or null;
  wilson_tunings.main.init({
    elementId: "wilson-tunings-calculator",
    view: null,
  });
</script>
```

Basic styles can be found in the [index.html](https://github.com/diegovdc/erv-web/blob/main/src/_build_hooks/index.html) file.

### Development

#### Stack

- [Erv library](https://github.com/diegovdc/erv)
- [Shadow-cljs](http://shadow-cljs.org/)
- [Integrate with NPM modules](https://shadow-cljs.github.io/docs/UsersGuide.html#npm)
- [ClojureScript cheatsheet](https://cljs.info/cheatsheet/)

#### Installation and compilation

Install all dependencies.

```bash
npm run install
```

This project uses npm and the committed `package-lock.json`. Do not add a
`pnpm-lock.yaml`: Netlify will choose pnpm when that file exists, and pnpm's
non-hoisted `node_modules` prevents shadow-cljs from resolving React's
transitive JS dependencies.

Watch compile with with hot reloading, using the `browser` target as example.

```
npm run watch:browser
```

The above command will also start a server at port `5000` so that you can open `http://localhost:5000` and load the website.

### Production release

Build production builds for each target.

```bash
# Build all targets
npm run release
# or
npm run release:app
npm run release:library
npm run release:browser
```

#### Browser

```bash
# Build the JS bundle
npm run release:browser

# Serve the demo at http://localhost:5000
npm run start:browser
```

This will generate a file inside `build/browser/browser-main.js`, and use it from the generated `build/browser/index.html` which loads the script.

The `browser-main.js` file contains your JavaScript logic, so copy that into your server and load it into your main website HTML. See the provided `src/_build_hooks/index.html` as an example.

- [Browser target](https://shadow-cljs.github.io/docs/UsersGuide.html#target-browser)

### REPL

Start a REPL connected to current running program, `app` for the `:build-id`:

```bash
npx shadow-cljs cljs-repl app
```

### Tests

Run the unit tests:

```bash
npm test
```

`npm test` runs both the ClojureScript unit tests and the Node tests for the
Netlify share function.

Install the Playwright Chromium browser once, then run the browser end-to-end
tests. The end-to-end suite covers editor UI workflows only; audio output and
MIDI hardware are not exercised.

```bash
npm run test:e2e:install
npm run test:e2e
```

`test:e2e` rebuilds the browser release first. To rerun against an existing
build, use `npm run test:e2e:run`.

### Editor workflow

- Every tuning generator can be rotated from the Tuning generator box. The
  Scale Archive keeps its rotation input in the inline archive browser; other
  generators expose the same rotation control after a scale is selected.
  Rotation commits immediately and recomputes transformation steps.
- MOS transformations include a Rotate degrees control that cyclically rotates
  the selected degree pattern before applying it.
- Invert scale reflects each note through the period using its reciprocal.
  Normalize scale can target a listed degree or a custom ratio/cents interval.
- Ratio fields and note lists share one interval parser. Ratio fields accept
  integers, fractions, decimals, scientific notation, and spaces around `/`;
  note fields also accept cents such as `700c`.
- The Scale library modal is a Scale explorer with size, name/description, and
  rational filters plus pagination for saved scales.
- The Scale explorer can export the saved collection as EDN or JSON, or as a
  zip containing `.scl` and `.kbm` files. See
  [Collection export format](#collection-export-format).
- The scale ratios panel shows ratio values with their cents values: exact
  ratios use ratio strings, native ratios use decimal strings, and cents-only
  intervals show cents alone.
- The visualizer selector includes a Pitch wheel + lattice mode. The pitch
  wheel is a compact inset in the top-left of the lattice view.
- When the current scale is a subset of its source tuning, the pitch wheel and
  lattice expose a Source tuning option. Missing source notes are drawn as
  virtual pitch-wheel lines or as virtual lattice nodes; highlighting still
  applies to notes from the current subscale. The lattice also has a Hide
  virtual node labels option.
- The Intervalic table visualizer shows each scale mode as a row and each
  interval (in cents) as a cell. Intervals that appear in more than one column
  get a red outline. A played scale degree is highlighted once in every mode
  row, at the column where that degree lands in the mode; this updates the DOM
  directly without rerendering the editor.

### Keyboard input

The editor and Harmonic Experience can play the current scale from a QWERTY
keyboard. The key rows are:

```
zxcvbnm,./
asdfghjkl;'
qwertyuiop[]
1234567890-=
```

The rows are flattened in that order into a straight MIDI sequence centered on
MIDI 60. With the default 45 keys, `w` is MIDI 60 and the full range is
38-82. `keyboard.cljs` maps physical key codes, so Shift and the active
keyboard layout do not change the mapping.

Keyboard events are ignored while focus is in a text-entry control (`input`
text types, `textarea`, contenteditable, and ARIA textbox/searchbox roles) and
when Ctrl, Meta, or Alt is held. Other controls keep their keyboard behavior.
Keyup sends note-off; notes are also released on blur, focus entering a text
field, route change, and page hide. Audio starts on the first mapped keydown,
without requiring MIDI to be enabled.

The code-level configuration lives in the `config` atom in `keyboard.cljs`:

```clojure
{:center-midi 60
 :key-step 1
 :velocity-min 70
 :velocity-max 110}
```

Each note-on gets a random integer MIDI velocity within the configured range,
converted to the 0-1 velocity used by the existing note handlers. An
isomorphic qwerty/isokeys layout is deferred; see
[REPORT_ERV_LIB_API.org](REPORT_ERV_LIB_API.org).

### Editor architecture

Editor state and mutation handlers live in `src/wilson_tunings/editor/core.cljs`.
Generator views live in `editor/generators.cljs` and receive their state slice
plus event callbacks; the visualizer selector/panel lives in
`editor/visualizer_panel.cljs`. MIDI input is isolated in `midi.cljs`, the
player bridges notes to the synth and runtime, and visualizers consume active
note payloads through `runtime.cljs`. QWERTY keyboard input is handled by
`keyboard.cljs` and enters the same active MIDI handler.

### Collection export format

The scale explorer exports all saved scales, ignoring its current filters. The
EDN and JSON files share this wrapper:

```clojure
{:format :erv-web/scale-collection
 :version 1
 :scales [...]}
```

Each scale follows the `erv.types/ScaleData` shape (`:meta` and `:scale`) and
adds `:name`, `:description`, and `:rational?`. `:rational?` is true when every
note's `:bounded-ratio` is an exact ratio.

In EDN, exact ratios are written as EDN ratio literals, for example
`:bounded-ratio 3/2`. Exact ratio fields also get string backup fields:
`:erv/exact-bounded-ratio`, `:erv/exact-bounding-period`, and, when present,
`:erv/exact-ratio`.

In JSON, `:bounded-ratio` and `:bounding-period` are numbers. When the source
value was exact, the same `:erv/exact-*` fields hold its exact string
representation. Native ratios have no exact backup.

The zip contains a `.scl` and a `.kbm` for each exportable scale. Scales
without a `1/1` note or mapping degrees are skipped.

### Shared links and MongoDB

Shared scale and session links are generated only when the user requests them
from the editor's Share dialog. The editor no longer mirrors its state into the
browser URL; each share link points to a stored snapshot instead.

The browser calls the Netlify Function at `/api/share` (see
`netlify/functions/share.mjs`). The function owns the MongoDB connection, so
credentials never enter the browser bundle. `netlify.toml` exposes the function
at that path and keeps the editor's client-side routes working.

Configure the function environment in Netlify:

- `MONGODB_URI` (required) is the MongoDB connection string.
- `MONGODB_DB` (optional) selects the database; it defaults to `erv-web`.
- `MONGODB_URI` includes the credentials; separate `MONGODB_USERNAME` and
  `MONGODB_PASSWORD` variables are not read by the function.
- In Netlify, mark only `MONGODB_URI` as containing a secret. `APP_ENV` and
  `MONGODB_DB` are non-secret configuration values.
- Production Netlify contexts use `scale_links_prod` and
  `session_links_prod`.
- Other contexts (local, deploy previews, branch deploys) use
  `scale_links_dev` and `session_links_dev`.
- The function reads Netlify's runtime deploy context to select the
  collections. `APP_ENV=prod` or `APP_ENV=dev` is used as a fallback when no
  deploy context is available (for example, direct local invocation).

The collections and their shortcode indexes are created on first use. The
browser only sends/receives the opaque serialized editor state; `MONGODB_URI`
and other secrets must stay in Netlify's environment settings and must not be
committed to this repository.

For local development, run the app with Netlify Dev (or another local function
runner) so that `/api/share` is available.

### Scale Archive

The editor's Tuning generator includes a Scale Archive browser. The generated
archive data lives under `archives/` and currently contains three databases:
`scala-archive`, `semantic-danielou-53`, and `narenratan-scale-library`. Each
has a `*-directory.edn` file plus one EDN scale file per entry in a directory of
the same name.

Refresh the committed data with:

```bash
npm run archives:build
```

The command uses the `:archives` alias in `deps.edn`, which depends on the
`io.github.diegovdc/scale-archive` Git repository at a pinned SHA, and copies
the dependency's committed `resources/data-sets` into `archives/`. The SCL
parser is not run here; regenerate the dependency's datasets in `scale-archive`
when new archive data is needed. The build hook copies `archives/` into the
browser build. Entries without filenames remain unnamed and are shown and
identified by their unique ID; duplicate IDs are removed.

Both the full browser and the Tuning generator's inline mini browser start with
no archive selected. Choose an archive first. The full browser then filters by
size, description, filename, and rational/non-rational status, with paginated
results; selecting a scale loads it for MIDI preview, and using it applies it to
the editor. The mini browser asks for a size and rational filter, then makes
the Scale dropdown available. Keyboard Up/Down changes selections immediately
and commits them to the editor. Left/Right on the focused scale dropdown adjust
the rotation by one, and the Rotation input sets it directly; rotation changes
commit too. The mini browser uses the reusable keyboard-friendly
`quick-select` component in `src/wilson_tunings/quick_select.cljs`, which
supports optional `:on-left` and `:on-right` callbacks.

Harmonic Experience archive links include an `archive` query parameter so
links identify the right database. Older links without that parameter default
to `scala-archive`.

Integer and ratio tokens in the scale files are parsed through
`erv.utils.exact/parse-ratio`, so rational scales remain exact when their
period is exact. When a scale's period is native (non-exact), the reader
normalizes its note ratios to native values as well, preventing mixed
exact/native arithmetic. Ratio values remain visible in the interface.
Additional archive databases can be added to `archive-databases` in
`src/wilson_tunings/scale_archive.cljs` after generating their directory and
scale files into `archives/`.

### License

MIT
