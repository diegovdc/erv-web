# Editor architecture and re-frame migration plan

Status: Phase 1 complete — ownership, target state shape, and migration gates.
No editor state has been moved into `app-db` yet.

## Scope and decisions

- `re-frame` owns editor document state, editor UI state, and editor resources
  (libraries, dialogs, request status).
- MIDI, synth, active notes, Quil sketches, and visualizer state stay outside
  `re-frame`. They remain in the existing runtime and visualizer modules.
- The editor does not mirror its state into the browser URL. Its snapshots are
  too large; sharing remains an explicit, server-backed action. Other tools can
  adopt query-string or router-based state independently.
- The editor will use stable tab IDs and a single tab collection. The current
  `editor-state` / `tab-session` split and snapshot-on-switch pattern will be
  removed during migration.
- Side-effectful operations become pure transitions plus named effects. Event
  handlers must not call `localStorage`, `fetch`, file download, clipboard,
  runtime, or focus functions directly.
- The editor is the migration pilot. Other tools keep their current local state
  and move only when shared state or deep linking justifies it.
- Dependency upgrades (including React/Reagent/re-frame) are a separate change.
- Tailwind and the design-system page remain deferred until after the editor
  state migration.
- The unused-supertuning display task is complete via the Source tuning option.

## Current state and ownership map

The editor is the largest stateful subsystem in the application. Its document
and UI state currently live in several global Reagent atoms:

- `editor-state`: active tab, generator inputs/results, scale data, steps,
  visualizer options, and modal/preview flags.
- `tab-session`: inactive tab snapshots, active index, and session metadata.
- `scale-library` / `session-library`: persisted resources.
- dialog, library, explorer, export-status, and share-request atoms.

The two document atoms are manually synchronized. That duplication is the
main architectural risk to remove.

| State today | Contents | Target owner |
| --- | --- | --- |
| `editor-state` | Active tab document plus transient UI flags | `:editor/tabs` (document) and `:editor/ui` (transient) |
| `tab-session` | Inactive tab snapshots, active index, session name/description, initialization | `:editor/session`, `:editor/tabs`, `:editor/tab-order`, `:editor/active-tab-id` |
| `scale-library`, `session-library` | Saved scale and session resources | `:editor/resources` |
| `scale-save-dialog`, `scale-library-open?`, `session-save-dialog`, `session-library-open?`, `share-dialog-open?` | Dialog state | `:editor/ui` |
| `scale-explorer-filters`, `scale-explorer-page`, `collection-export-status` | Explorer/export UI state | `:editor/ui` |
| `share-requests` | Async share request status | `:editor/ui/share` |
| `runtime/scale-context`, `runtime/player-scale`, `runtime/active-notes`, `runtime/visualizers` | Active scale, native player scale, active notes, adapter registry | Keep outside `re-frame` |
| `player`, `midi`, `synth` atoms | MIDI state, synth settings, audio objects, voices | Keep outside `re-frame` |
| Lattice/pitch-wheel/intervalic wrapper atoms | Quil and DOM visualizer state | Keep outside `re-frame` |
| Meru and Scale Archive picker atoms | Picker browsing, caches, and local filters | Keep local for now; the editor receives the committed result through callbacks/events |
| Other tool atoms | Mos, CPS, archive, Meru, analyzers, etc. | Leave unchanged for this migration |
| `:current-route` | Router state | Keep in the existing top-level `app-db` |

### Document, UI, and resources

- **Document/tab state**: name, description, generator inputs/results, generator
  scale data, current scale data, steps, next step ID, and visualizer options.
  This is what switching tabs and session sharing needs.
- **UI state**: open panels, modal flags, preview flags, explorer filters/page,
  and share dialog state. This is excluded from share snapshots.
- **Resources**: saved scale/session libraries and async request status. These
  are excluded from share snapshots and are loaded/saved through effects.
- **Derived state**: active tab, final scale after steps, lattice data, ratio
  sets, node indexes, and active-note payloads are not duplicated as stored
  editor state. Derive them with subscriptions or keep them in runtime.

## Target `app-db` shape

The shape below is intentionally illustrative; exact nested key placement can
be refined during extraction. The ownership boundaries are the contract.

```clojure
{:current-route ...

 :editor
 {:session {:name "..."
            :description "..."}

  :tabs {tab-id {:id tab-id
                 :name "..."
                 :description "..."

                 :generator-type :custom-ratios
                 :generator-inputs {...}
                 :generator-scale-data {...}

                 :scale-data {...}
                 :steps [...]
                 :next-step-id 1

                 :visualizer :pitch-wheel
                 :visualizer/source-tuning? false
                 :lattice/coords-mode :auto
                 :lattice/custom-edges #{}
                 :lattice/hide-virtual-node-labels? false}}

  :tab-order [tab-id ...]
  :active-tab-id tab-id

  :ui {:tabs {tab-id {:open-item :generator
                      :generator-modal-open? false
                      :meru-favorites-open? false
                      :add-step-modal-open? false
                      :export-modal-open? false}}
       :dialogs {...}
       :share {:dialog-open? false
               :requests {...}}
       :scale-explorer {:filters {...}
                        :page 0}
       :collection-export {:status nil}}

  :resources {:scale-library [...]
              :session-library [...]}}}
```

Important invariants:

- Exactly one active tab; `:active-tab-id` is always present in `:tab-order`.
- Tab IDs are stable. Switching tabs does not copy the active tab into a
  separate snapshot store.
- The current scale is the result of the generator plus the ordered steps, or
  the generator scale when there are no steps.
- Supertuning remains a superset of the current scale after transformations.
- Share snapshots include only the session and document tabs. They never include
  resources, UI state, libraries, or transient modal/preview flags.
- No Promises, Tone objects, Quil sketches, DOM nodes, or functions are stored
  in `app-db`.

## Pure logic and effect boundaries

The extraction target is:

- `editor/model.cljs`: normalization, tab lifecycle/snapshot helpers, generator
  preview/commit transitions, step-chain application and recomputation, library
  transitions, and share snapshot construction.
- `editor/events.cljs`: `re-frame` event registrations. Handlers obtain all
  input from `db`/event arguments and return state plus effects.
- `editor/fx.cljs`: effect handlers for browser/network/runtime integration.
- `editor/subs.cljs`: layered subscriptions for active tab, generator, steps,
  visualizer options, libraries, and request status.
- `editor/views/*.cljs`: components moved out of the large editor core.
- Existing `editor/transform.cljs`, `editor/generators.cljs`,
  `editor/export.cljs`, `editor/session.cljs`, and
  `editor/visualizer_panel.cljs` keep their current roles.

Representative effects:

| Effect | Responsibility |
| --- | --- |
| `::editor/sync-runtime` | Set or clear the runtime scale context after a committed tab/scale change. |
| `::editor/persist-library` | Write scale/session libraries to localStorage. Called only on explicit saves/deletes. |
| `::editor/fetch-share` | POST/GET share snapshots. Results return as success/failure events with a request token. |
| `::editor/download-file` | Create and revoke download blobs. |
| `::editor/copy-text` | Write to the clipboard. |
| `::editor/focus-element` | Focus an added step or validation target after render. |
| `::editor/confirm` | Wrap the current blocking confirmation flow; it can become a modal later. |

Async effects re-enter as events. Their request state lives in `app-db`; the
Promise itself does not. Obsolete responses are ignored using the existing
request-token pattern.

## Test plan

Current baseline: 66 CLJS tests / 414 assertions, 4 function tests, and 51 E2E
tests.

Add characterization tests while extracting the pure model, not against the
current private atom functions:

1. **Tabs/session**
   - Tab switching preserves name, generator inputs, steps, scale, and
     visualizer options.
   - Session snapshots exclude libraries, UI state, and preview flags.
   - Deleting the active tab leaves a valid active tab.
   - Snapshot/load round-trips do not mutate inactive tabs.
2. **Step chain**
   - Apply, remove, and edit recompute downstream steps correctly.
   - Same-size generator changes recompute; size-changing generators clear the
     chain after confirmation.
   - The displayed scale is always the last applied step's result.
3. **Generator preview/commit**
   - Preview affects runtime/display only and does not overwrite committed tab
     document state.
   - Commit persists the preview into the tab.
   - Closing the modal/leaving preview restores the committed scale.
4. **Libraries**
   - Save, replace, load, and delete for scales and sessions.
   - Case-sensitive duplicate handling.
   - LocalStorage effects happen only on save/delete, not on every draft change.
5. **Share requests**
   - Request, success, and failure transitions.
   - Stale responses are ignored by token.
   - Snapshot contents exclude libraries and UI state.
   - The editor URL is never mutated.
6. **Runtime synchronization**
   - Tab switches, committed generator changes, and transformations sync the
     runtime once with the current scale.
   - Clearing the editor clears runtime state.
   - Later, verify that note events do not dispatch `re-frame` events or trigger
     editor re-renders.

E2E remains the integration net. The first Phase 2 tests should be tab/session
and step-chain tests, because those protect the two riskiest migrations.

## Performance guardrails

- Never dispatch `re-frame` events from MIDI note-on/note-off, active-note
  callbacks, audio callbacks, or visualizer frame updates.
- Keep runtime as the direct, synchronous bus for note and visualizer events.
- Pass visualizer props at scale/option-change frequency only; do not subscribe
  visualizer wrappers to `app-db`.
- Use narrow subscriptions. Do not subscribe editor components to the whole
  `:editor` slice.
- Do not add persistence middleware that writes all of `app-db` on each change.
- Keep exact ratios where lattice identity/display requires them; prepare native
  values for MIDI/audio as runtime does today.
- Potential optimizations to measure later:
  - Cache active-scale ratio matching for the pitch wheel, which currently
    recomputes on note events.
  - Reuse scale-derived ratio sets across visualizers.
  - Profile transformations only after migration; they are not on the note path.

## Migration phases

1. **Completed** — baseline fixes, latest `erv` pin, and this ownership/schema
   note.
2. **Pure extraction and tests** — add characterization tests and move pure
   logic out of `core.cljs` without changing atom ownership or behavior.
3. **Editor document into `app-db`** — introduce the `:editor` slice, stable tab
   IDs, and events; migrate `editor-state` and `tab-session` together. Add
   runtime synchronization as an effect. Do not dual-write old atoms and
   `app-db`.
4. **Remaining editor state** — migrate libraries, dialogs, explorer state,
   export/share requests, and remove the remaining global atoms. Prefer small
   vertical slices.
5. **Views and follow-ups** — split views out of the editor core, measure the
   note path, then handle dependency upgrades and, later, Tailwind/design-system
   work.

Each phase must keep the unit tests, release build, and full E2E suite green.
For Phase 3 and later, also verify that active-note handling never touches
`app-db` and that no editor URL mutation was introduced.
