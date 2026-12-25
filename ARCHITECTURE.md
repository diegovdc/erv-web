# Editor architecture and re-frame migration plan

Status: Implemented. Phases 1–5 are complete. Editor document state, per-tab UI
state, libraries, and effects are owned by re-frame; the duplicate editor atoms
and the snapshot-on-switch model are removed; views are split out of
`editor.core`; and the note-path and subscription performance boundaries are
verified. Dependency upgrades and Tailwind/design-system work remain deferred.

## Scope and decisions

- `re-frame` owns editor document state, editor UI state, and editor resources
  (libraries and async request status).
- MIDI, synth, active notes, Quil sketches, and visualizer state stay outside
  `re-frame`. They remain in the existing runtime and visualizer modules.
- The editor does not mirror its state into the browser URL. Its snapshots are
  too large; sharing remains an explicit, server-backed action. Editor code
  reads URL query parameters for shared links and builds share URLs, but never
  mutates the editor URL.
- The editor uses stable tab IDs and one ordered tab vector. The old
  `editor-state` / `tab-session` split and snapshot-on-switch pattern are gone.
- Side-effectful operations use named effects. Event handlers receive all input
  from `db` or event arguments and do not call `localStorage`, `fetch`, file
  download, clipboard, runtime, or focus APIs directly.
- Meru and Scale Archive picker browsing, caches, and filters stay local to
  those pickers. The editor receives committed scales through callbacks and
  events.
- Other tools keep their current local state and move only when shared state or
  deep linking justifies it.
- Dependency upgrades (including React/Reagent/re-frame) are a separate change.
- Tailwind and the design-system page remain deferred until after this
  migration.
- The unused-supertuning display task is complete via the Source tuning option.

## Final ownership map

| State | Owner |
| --- | --- |
| Tab documents, tabs order, active tab, session metadata | `:editor/tabs`, `:editor/active-tab-id`, `:editor/session` |
| Per-tab transient UI | `:editor/ui :tabs`, keyed by stable tab ID |
| Global editor UI: dialogs, explorer filters/page, export status, share requests | `:editor/ui` |
| Saved scale and session libraries | `:editor/resources :scale-library` and `:session-library` |
| Derived active document and active tab UI | `:editor/document` and `:editor/active-ui` subscriptions |
| Runtime scale context, player scale, active notes, visualizer adapters | `wilson-tunings.runtime` (outside re-frame) |
| MIDI, synth, and player atoms | Existing MIDI/synth/player modules |
| Lattice, pitch-wheel, intervalic wrapper atoms | Existing visualizer modules |
| Meru and Scale Archive picker atoms | Local picker modules |
| Other tool atoms | Unchanged for this migration |
| Router state | Existing top-level `app-db` `:current-route` |

No editor state atom or duplicate snapshot store remains. `editor.core` is only
the route entry point; it renders the shell from `editor.views.shell`.

### Document, UI, and resources

- **Document/tab state**: name, description, generator inputs/results,
  generator scale data, current scale data, steps, next step ID, and visualizer
  options. This is what tab switching and session sharing need.
- **UI state**: per-tab open panel, modal flags, export draft, generator
  preview, and scale-panel visibility, plus global dialog, explorer, export
  status, and share-request state. UI state is excluded from share and saved
  snapshots.
- **Resources**: saved scale/session libraries and their persisted forms.
  Resources are excluded from share snapshots and are loaded/saved only through
  explicit effects.
- **Derived state**: active tab, active tab UI, final scale after steps, lattice
  data, ratio sets, node indexes, and active-note payloads are not duplicated in
  `app-db`. They are derived with subscriptions or kept in runtime.

Generator preview state is UI state, stored as `:generator-preview` in the
active tab UI. Legacy documents with `:preview?` flags are normalized on load
and the flags are stripped from snapshots.

## `app-db` shape

The exact values are illustrative; the ownership boundaries are the contract.

```clojure
{:current-route ...

 :editor
 {:session {:name "..."
            :description "..."}

  :tabs [{:id 1
          :name "..."
          :description "..."

          :generator-type :custom-ratios
          :edo {...}
          :ratio-mos {...}
          :cps {...}
          :custom-ratios {...}
          :tritriadic {...}
          :cross-set {...}
          :diamond {...}

          :generator-scale-data {...}
          :selected {...}
          :scale-data {...}
          :steps [...]
          :next-step-id 1

          :visualizer :pitch-wheel
          :visualizer/source-tuning? false
          :lattice/coords-mode :auto
          :lattice/custom-edges #{}
          :lattice/hide-virtual-node-labels? false}
         ...]

  :active-tab-id 1

  :ui {:tabs {1 {:open-item :generator
                 :generator-modal-open? false
                 :meru-favorites-open? false
                 :scale-archive-open? false
                 :add-step-modal-open? false
                 :export-modal-open? false
                 :export {...}
                 :generator-preview nil
                 :scale-panel-open? true}}
       :share-dialog-open? false
       :share-requests {}
       :scale-library-open? false
       :scale-explorer-filters {:size "" :text "" :rational :any}
       :scale-explorer-page 0
       :collection-export-status nil
       :scale-save-dialog nil
       :session-library-open? false
       :session-save-dialog nil}

  :resources {:scale-library [...]
              :session-library [...]}}}
```

Important invariants:

- Exactly one active tab; `:active-tab-id` always refers to a tab in
  `:editor/tabs`. Tab vector order is display order.
- Tab IDs are stable. Switching tabs does not copy the active tab into a
  separate snapshot store.
- The current scale is the result of the generator plus the ordered steps, or
  the generator scale when there are no steps.
- Supertuning remains a superset of the current scale after transformations.
- Share snapshots include only the session and document tabs. They never include
  resources, UI state, libraries, or transient modal/preview state.
- Saved scale and session snapshots strip transient UI and legacy preview flags.
- Per-tab UI is keyed by stable tab ID. Missing entries fall back to UI
  defaults; deleted tabs remove their UI entry.
- No Promises, Tone objects, Quil sketches, DOM nodes, or functions are stored in
  `app-db`.

## Pure logic, commands, and effects

Final module boundaries:

- `editor/model.cljs`: pure normalization, tab/session transitions, generator
  application and generation plans, step application/removal plans, step-chain
  recomputation, library transitions, and share snapshot construction.
- `editor/tabs.cljs`: pure stable-tab collection lifecycle and snapshot helpers.
- `editor/ui.cljs`: pure per-tab UI lookup, update, reset, and preview helpers.
- `editor/events.cljs`: re-frame event registrations. Handlers obtain all input
  from `db` or event arguments and return state plus effects.
- `editor/fx.cljs`: effects for browser, localStorage, network, runtime, focus,
  clipboard, download, and confirmation integration.
- `editor/subs.cljs`: narrow subscriptions for the active document, active tab
  UI, tabs, session, dialogs, explorer state, and libraries.
- `editor/export.cljs`: pure export validation, KBM option parsing, and file
  builders.
- `editor/presentation.cljs`: pure display helpers, labels, summaries, and
  generator display state.
- `editor/actions.cljs`: command adapters used by views. They dispatch named
  events, perform pure lookups, and bridge imperative picker callbacks. No
  browser, storage, network, clipboard, or download API is called here directly;
  the shared synchronous confirmation bridge is the deliberate exception.
- `editor/views/*.cljs`: view namespaces split by concern: `generator`, `steps`,
  `export`, `library`, `share`, `layout`, and `shell`.
- `editor/core.cljs`: route entry point only, rendering `editor.views.shell`.
- `editor/transform.cljs`, `editor/generators.cljs`, `editor/session.cljs`, and
  `editor/visualizer_panel.cljs` keep their existing roles.

Representative effects:

| Effect | Responsibility |
| --- | --- |
| `:editor/sync-runtime` | Sync the runtime scale context from a document after a committed tab or scale change. |
| `:editor/set-runtime-scale` | Set or clear the runtime scale for previews and step-chain changes. |
| `:editor/read-libraries` | Read saved scale/session libraries from localStorage after initialization. |
| `:editor/persist-scale-library` / `:editor/persist-session-library` | Write a library after an explicit save or delete. |
| `:editor/fetch-share` / `:editor/fetch-shared-link` | Create or resolve server-backed share snapshots; results re-enter as events with request tokens. |
| `:editor/download-file` | Create and revoke download blobs. Used by the `:editor/download-files` event. |
| `:editor/copy-to-clipboard` | Write share text to the clipboard. |
| `:editor/focus-step` | Focus and scroll an added step after render. |
| `:editor/confirm` | Run the blocking confirmation flow and dispatch confirm/cancel events. |

Async effects re-enter as events. Their request state lives in `app-db`; the
Promise itself never does. Obsolete share responses are ignored using the
existing request-token pattern.

Confirmation is an effect for step application/removal and generator
application. The Scale Archive mini-browser callback needs an immediate boolean
for its local selection/rotation rollback; that single bridge uses
`fx/confirm!`, the same `js/confirm` seam as the effect. This is the deliberate
synchronous exception.

## Performance guardrails

- Runtime note events are a direct synchronous bus. `runtime.cljs`,
  `player.cljs`, `synth.cljs`, `midi.cljs`, `editor/visualizer_panel.cljs`, and
  the visualizers contain no re-frame dependency. Note callbacks update runtime
  and visualizer atoms only and do not dispatch re-frame events. A runtime unit
  test guards the dispatch boundary.
- Editor views use narrow subscriptions such as `:editor/document`,
  `:editor/active-ui`, `:editor/session`, and specific library/dialog keys. No
  component subscribes to the whole `:editor` slice, and no visualizer wrapper
  subscribes to `app-db`.
- Visualizer props are passed from the editor layout at scale/option-change
  frequency.
- No persistence middleware writes all of `app-db` on every change. Library
  persistence is explicit in save/delete events.
- The editor never mutates the browser URL. Share link generation and shared
  link reading are handled by effects; the E2E suite asserts the editor URL
  stays clean.
- Exact ratios are preserved where lattice identity/display requires them;
  native values are prepared at the runtime boundary, as before.
- Potential later optimizations, not required for this migration: cache
  active-scale ratio matching for the pitch wheel, reuse scale-derived ratio
  sets across visualizers, and profile transformations once dependency upgrades
  are on the table.

## Test coverage and verification

At migration completion: 92 CLJS tests / 616 assertions, 4 function tests, 51
E2E tests, and a green release build.

Coverage includes:

1. **Tabs/session**: stable IDs, tab add/delete/switch, snapshot round-trips,
   shared-tab replacement, excluded UI/preview fields, and libraries.
2. **Step chain**: apply/remove plans, confirmations, downstream recomputation,
   editing, and same-size/size-changing generator application.
3. **Generator preview/commit**: preview state in UI, event-driven generation,
   confirmation, and committed/preview runtime synchronization.
4. **Libraries**: save, replace, load, delete, case-sensitive duplicate handling,
   explorer state, and explicit persistence effects.
5. **Share requests**: request status/tokens, success/failure handling, snapshot
   contents excluding libraries and UI, and the untouched editor URL.
6. **Runtime synchronization**: tab switches, committed generator changes,
   transformations, and the note path staying independent of re-frame.
7. **Export**: SCL/KBM output, missing-period warnings, KBM option validation,
   and collection exports.
8. **E2E**: 51 browser scenarios cover the editor, generators, transformations,
   visualizers, scale archive, export, share, session, and library flows.

Static checks use `clj-kondo` on touched files; changes were verified with the
unit suite, the browser release build, and the full E2E suite.

## Migration phases

1. **Completed** — baseline fixes, latest `erv` pin, and this ownership/schema
   note.
2. **Completed** — pure extraction and characterization tests: model, tabs, UI,
   generator planning, step plans, export validation, presentation helpers, and
   their tests moved out of the editor core.
3. **Completed** — editor document into `app-db`: stable tab IDs, tab lifecycle
   events, derived active document, and runtime synchronization as effects.
4. **Completed** — remaining editor state: per-tab UI, libraries, dialogs,
   explorer state, export/share request status, and all editor effects moved
   behind named effects; duplicate atoms removed.
5. **Completed** — views split into `editor/views/*.cljs`, note path and
   subscription boundaries verified, and editor URL behavior checked.

Deliberate boundaries and deferred work:

- Runtime, MIDI/audio, and visualizer state remains outside re-frame by design.
- Meru and Scale Archive picker browsing/caches remain local; only committed
  scales enter editor state.
- Scale Archive's synchronous commit callback uses the shared `fx/confirm!`
  bridge to preserve its local rollback behavior.
- Dependency upgrades and Tailwind/design-system work are out of scope for this
  migration and remain deferred.
