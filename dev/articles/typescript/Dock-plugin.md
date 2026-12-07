# Dock plugin

The module of the dock plugin’s class, whose frontend draws the page.

## dock

The module of the dock plugin’s class, dock_plugin of blockr.dock, which
blockr.dock lists in R with the class’s id. Its default export is the
class without its id, whose `frontend` core calls with the page’s
element
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#the-frontend>).
The frontend draws the page as a React app on the one copy of React that
core puts on the page, with the layout drawn by dockview, which the
module’s bundle holds. The dock reads four board options: its own
compact, view_tabs and sync_rails, and core’s dark_mode. The guide to
the client of blockr.dock follows how the frontend starts on a board,
how it draws the active view and how it writes into the dock’s state
what the user changes with a gesture
(<https://bristolmyerssquibb.github.io/blockr.dock/dev/articles/client.html>).

### api

> `const` **api**: `1` = `API`

Defined in:
[srcts/modules/dock/index.tsx:116](https://github.com/BristolMyersSquibb/blockr.dock/blob/967e2c83e35c50f45c19397b8f0e24c2c2e7d907/srcts/modules/dock/index.tsx#L116)

The major of core’s JS API that the module was built against, which core
checks as it loads the module.

------------------------------------------------------------------------

### default

> **default**: `object`

Defined in:
[srcts/modules/dock/index.tsx:190](https://github.com/BristolMyersSquibb/blockr.dock/blob/967e2c83e35c50f45c19397b8f0e24c2c2e7d907/srcts/modules/dock/index.tsx#L190)

The plugin class without its id, with its `state`, its `commands` and
its `frontend`.

#### Type Declaration

| Name | Type | Default value | Description | Defined in |
|----|----|----|----|----|
|  `state` | `object` | \- | The dock’s state, with its schema, its default and its `update`. | [srcts/modules/dock/index.tsx:192](https://github.com/BristolMyersSquibb/blockr.dock/blob/967e2c83e35c50f45c19397b8f0e24c2c2e7d907/srcts/modules/dock/index.tsx#L192) |
| `state.schema` | `Readonly`\<`Record`\<`string`, `Json`\>\> | \- | The schema of the dock’s state, which the build generates from the state’s types. | [srcts/modules/dock/index.tsx:197](https://github.com/BristolMyersSquibb/blockr.dock/blob/967e2c83e35c50f45c19397b8f0e24c2c2e7d907/srcts/modules/dock/index.tsx#L197) |
| `state.default` | `DockState` | `defaultState` | The state of a board that holds none for the dock, with no view. | [srcts/modules/dock/index.tsx:199](https://github.com/BristolMyersSquibb/blockr.dock/blob/967e2c83e35c50f45c19397b8f0e24c2c2e7d907/srcts/modules/dock/index.tsx#L199) |
| `state.update()` | (`delta`, `board`, `plugin`) =\> `Patch`\[\] | \- | Returns the patches that keep the dock’s state in step with each change that the store applies, as when a block leaves the board. | [srcts/modules/dock/index.tsx:204](https://github.com/BristolMyersSquibb/blockr.dock/blob/967e2c83e35c50f45c19397b8f0e24c2c2e7d907/srcts/modules/dock/index.tsx#L204) |
|  `commands` | readonly `Command`\<`Json`, `unknown`\>\[\] | `dockCommands` | The dock’s commands, which core registers under the package of the class. | [srcts/modules/dock/index.tsx:207](https://github.com/BristolMyersSquibb/blockr.dock/blob/967e2c83e35c50f45c19397b8f0e24c2c2e7d907/srcts/modules/dock/index.tsx#L207) |
|  `frontend` | `object` | \- | The frontend, which draws the page. | [srcts/modules/dock/index.tsx:209](https://github.com/BristolMyersSquibb/blockr.dock/blob/967e2c83e35c50f45c19397b8f0e24c2c2e7d907/srcts/modules/dock/index.tsx#L209) |
| `frontend.render()` | (`__namedParameters`) =\> `Promise`\<(() =\> `void`) \| `undefined`\> | \- | Draws the bar, the active view, the options sidebar and the toasts in the page’s element, and returns the cleanup that undoes what it set up. | [srcts/modules/dock/index.tsx:123](https://github.com/BristolMyersSquibb/blockr.dock/blob/967e2c83e35c50f45c19397b8f0e24c2c2e7d907/srcts/modules/dock/index.tsx#L123) |
| `frontend.show()` | (`__namedParameters`) =\> `Promise`\<`void`\> | \- | Has the active view show the panel of a block or of a plugin, through the dock’s command show_panel. | [srcts/modules/dock/index.tsx:179](https://github.com/BristolMyersSquibb/blockr.dock/blob/967e2c83e35c50f45c19397b8f0e24c2c2e7d907/srcts/modules/dock/index.tsx#L179) |
| `frontend.advanced()` | (`args`) =\> () =\> `void` | `showAdvanced` | Shows an advanced action in the options sidebar, in place of core’s dialog. | [srcts/modules/dock/index.tsx:186](https://github.com/BristolMyersSquibb/blockr.dock/blob/967e2c83e35c50f45c19397b8f0e24c2c2e7d907/srcts/modules/dock/index.tsx#L186) |
