---
name: lispm-ui
description: Build, review, or package GNU Emacs applications using LispM UI and LispM Kit. Use for interactive buffers, forms, graphical and terminal layouts, shared LispM UI components, standalone launchers, or LispM App Store integration.
license: AGPL-3.0-or-later
---

# Build a LispM UI application

Start with the action the user will repeat. Decide what the user can change, which
object stays selected, and what must survive a redraw, a view switch, or a restart.
Implement that loop before adding panels or choosing a theme.

## Work against the consumer's SDK

Find the application's `Package-Requires`, any pinned SDK revision, and its actual
load path. Set `LISPM_UI` to the directory containing `lispm-ui.el`. When this
skill is installed separately, use the project's checkout or the matching revision
of [LispM UI](https://github.com/LispMachineLab/lispm-ui).

```sh
emacs -Q --batch -L "$LISPM_UI" -l lispm-ui \
  --eval '(princ (list emacs-version (locate-library "lispm-ui")
                       (symbol-file (quote lispm-kit-define-app))))'
```

The Git release tag and Emacs package header can differ. For example, the
`v0.17.0` release declares package version `0.14.5`. Check the exact symbol and
its signature in the version a user will install. Use the package header for
the dependency minimum and pin a commit when a build needs a specific API.
If a new control is optional, load its public feature with `require` and
`noerror`, check the function, and exercise both implementations. A feature on
an open PR may be missing from the Store's pinned version.

## Choose a starting point

Read the relevant files in that SDK. The examples run with only Emacs and LispM UI.

| Need | Start here | What to reuse |
| --- | --- | --- |
| One interactive view | `examples/hello-counter.el` | `lispm-kit-define-app`, commands, state updates |
| List and detail views | `examples/notes-app.el` | Stable IDs, route parameters, history, sidebar |
| Settings or a validated dialog | `examples/settings-form.el` | `lispm-ui-form`, conditional fields and validation |
| A custom canvas or document | `lispm-ui-view.el`, `lispm-ui-draw.el`, `lispm-ui-scene.el` | View mode, focus, drawing and hit testing |
| A new shared control | `lispm-ui-controls.el`, `lispm-ui-controls-extra.el`, `test/lispm-ui-public-api-test.el` | Interaction conventions, public API and compatibility tests |

For example, from a source checkout run
`emacs -Q -L "$LISPM_UI" -l "$LISPM_UI/examples/notes-app.el" -f lispm-ui-example-notes`.

Keep the domain model, data files, editing rules and commands in the application.
Expose an interactive, autoloadable entry point that runs under `emacs -Q` without
Desktop. Desktop can host the command through public APIs. Avoid reaching into
another package's double-hyphen internals, even behind a feature check.

## Make interaction survive rendering

- **State.** For an App Kit route the renderer receives `(app state params)`.
  Return a string, or insert controls and return nil. A returned string is
  inserted automatically. Update through `lispm-kit-app-dispatch` and return
  the updated plist. The dispatcher writes the keys provided. Set a cleared
  field explicitly to nil. Keep rendering free of state changes.
- **Commands.** Bind a key and an on-screen control to the same action.
  `lispm-ui-insert-push-button` takes a zero-argument callback. Use lexical
  binding for closures. In a custom buffer derive from `lispm-ui-view-mode`,
  set `lispm-ui-view-render-function` locally, and keep Tab, Shift-Tab, Return
  and cancellation usable. A drawn label alone has no action.
- **Selection.** Store stable IDs and full paths. Two occurrences of a shared
  object can have different positions. Resolve the edited object once and
  derive each view from the same state. For example, after editing one nested
  link, switch from graph to matrix and back. Check the same path, second
  branch, selection and edit. Keep frequently used navigation in a stable
  location as text wraps.
- **Geometry.** Measure the target window. Use the same layout result for
  drawing and pointer regions, including offsets introduced by padding or
  scaling. For SVG, check `display-graphic-p` and `lispm-ui-tty-p` on the
  target frame. A graphical Emacs can lack SVG. Use pixel dimensions and
  `lispm-ui-text-width` for graphical layout, cell dimensions and
  `string-width` for text. Invalidate cached measurements when the frame,
  display mode or font changes. Give text users an equivalent way to select
  and edit.
- **Redraw.** For custom views use `lispm-ui-with-preserved-scroll` with stable
  `lispm-ui-item-key` properties where a list can move. Keep face remaps,
  hooks, timers and overlays local to their owner. Dispose of them on close.
  Reserve frame resizing, global appearance changes and process exit for a
  dedicated standalone launcher.

## Keep data portable

Use the application's own translation domain with `lispm-kit-i18n-define`
and `lispm-kit-tr`, or its existing catalog. Keep program identifiers and
source text in English. Put translations and localized book content in data
files. Preserve placeholders and test long labels, non-Latin text and a
language change while an item is selected.

Resolve read-only assets relative to the module at load time or with
`lispm-kit-app-resource-file` and an explicit source fallback. Resolve writable
files with `lispm-kit-app-state-file` or a deliberate user directory. A relative
App Kit `:state-file` outside a bundle can resolve against the launch directory.
Use `:state-version` and `:migrate` when changing saved state. Check a missing
file, an older save and an unreadable save. Preserve the user's last good data.

## Verify the requested change

Run the SDK's standalone example tests from a clean Emacs process.

```sh
emacs -Q --batch -L "$LISPM_UI" \
  -l "$LISPM_UI/test/lispm-ui-examples-test.el" \
  -f ert-run-tests-batch-and-exit
```

For application changes, run the application's own ERT tests and launch its
actual command in a fresh profile. A graphical push button can occupy just
one space in the buffer. In ERT, start at `point-min`, locate its
`lispm-ui-label` with `text-property-search-forward` and `#'equal`, and
activate the button at the match start with `button-at` and `button-activate`.
Check that a redraw preserves the new state.

Exercise one edit by keyboard and pointer, resize, switch views, undo and
reopen. Check a narrow terminal and a real SVG frame when those paths are
affected. Batch ERT cannot establish visual fit or pointer accuracy.
Capture the application window alone when screenshots are requested.

For a shared-library change, check callers and old signatures before extending
an API. Keep defaults compatible. Add a regression test for an existing
consumer and one for the extension. Run `make test compile` in a disposable
checkout because the compile target removes bytecode. Use `make i18n` for
catalog changes and `make gallery` to inspect control states. Check the
consumer with both the released SDK and the proposed revision.

## Package or list an app when requested

- **macOS.** Read `PACKAGING.org` and `src/sdk/lispm-package.el` in the target SDK.
  Paths in the manifest are relative to that file. Separate `:entry-file`,
  `:files`, `:dependencies` and `:resources`. The builder probes the supplied
  Emacs runtime. Check its origin first and build in a fresh staging directory.
  Extract the final archive somewhere else, with spaces in the path, and
  launch it offline with a clean home and a separate `LISPM_APP_STATE_DIR`.
  Verify the bundle signature and report Apple notarization separately.
- **Other systems.** Check which targets the installed SDK actually builds.
  For an app-owned launcher, resolve paths from the launcher, quote them,
  ship the SDK assets and licenses, and state whether Emacs is bundled or a
  system dependency. Test the installed package on its target OS, outside
  the source checkout. Mark source-only bootstrap and smoke scripts
  `no-byte-compile: t` when package-vc would otherwise compile them.
- **Store.** Consult the current [catalog and contributor guide](https://github.com/LispMachineLab/lispm-store).
  Match the package name, autoloaded command, dependency IDs and package
  directory to the checkout. Pin the full commit behind the release tag.
  Check listing translations, artwork, About page and license. Run the
  catalog's `make check test-offline` and try a clean install from the actual
  Git URLs. Restart and invoke the command from its autoload. After an
  authorized merge, verify the default catalog and repeat the install.

Treat a published release, an open catalog PR and a live Store entry as
separate outcomes. Report only the steps actually completed.
