# Basic frontend and plugins

The modules of core’s plugin classes, its basic frontend among them, and
the module that draws the menus of board actions.

## basic

Core’s basic frontend, the module of the plugin class
basic_frontend_plugin of blockr.core, whose default export is the class
without its id, with the `frontend` that draws the page, as Drawing the
board has it
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#cores-basic-frontend>).
An app runs it unless another of its plugins is a frontend, and it draws
every board that the app opens. Its class requires the theme that it
draws in. The guide Plugins and the basic frontend follows how the
frontend draws the page, what it demands and has on screen, and where it
shows each notification
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html>).

### api

> `const` **api**: `1` = `1`

Defined in:
[srcts/modules/basic/index.tsx:63](https://github.com/BristolMyersSquibb/blockr.core/blob/bbc4db03d9dffb489a190731272c9635938cd9a6/srcts/modules/basic/index.tsx#L63)

The major of core’s JS API that the module was built against, which core
checks as it loads the module.

------------------------------------------------------------------------

### default

> **default**: `object`

Defined in:
[srcts/modules/basic/index.tsx:66](https://github.com/BristolMyersSquibb/blockr.core/blob/bbc4db03d9dffb489a190731272c9635938cd9a6/srcts/modules/basic/index.tsx#L66)

The plugin class without its id, with its `frontend`.

#### Type Declaration

| Name | Type | Description | Defined in |
|----|----|----|----|
|  `frontend` | `object` | The frontend, which draws the page. | [srcts/modules/basic/index.tsx:68](https://github.com/BristolMyersSquibb/blockr.core/blob/bbc4db03d9dffb489a190731272c9635938cd9a6/srcts/modules/basic/index.tsx#L68) |
| `frontend.render()` | (`__namedParameters`) =\> () =\> `void` | Draws the board that the store holds, and returns the cleanup that undoes what it set up. | [srcts/modules/basic/index.tsx:73](https://github.com/BristolMyersSquibb/blockr.core/blob/bbc4db03d9dffb489a190731272c9635938cd9a6/srcts/modules/basic/index.tsx#L73) |
| `frontend.show()` | (`__namedParameters`) =\> `void` | Opens the group of a block’s stack, or a plugin’s section, where the user collapsed it, and scrolls the card or the section into view. | [srcts/modules/basic/index.tsx:78](https://github.com/BristolMyersSquibb/blockr.core/blob/bbc4db03d9dffb489a190731272c9635938cd9a6/srcts/modules/basic/index.tsx#L78) |

## board-action-menu

Core’s menu, the module board_action_menu of blockr.core, which draws
every menu of board actions that menu() and trigger() open, whichever
package opens it, and whichever frontend draws the page, as Board
actions has it
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#what-a-frontend-gives>).
The blockr option board_action_menu names it unless the app names
another module.

### api

> `const` **api**: `1` = `1`

Defined in:
[srcts/modules/board-action-menu/index.tsx:93](https://github.com/BristolMyersSquibb/blockr.core/blob/bbc4db03d9dffb489a190731272c9635938cd9a6/srcts/modules/board-action-menu/index.tsx#L93)

The major of core’s JS API that the module was built against, which core
checks as it loads the module.

------------------------------------------------------------------------

### default

> **default**: `object`

Defined in:
[srcts/modules/board-action-menu/index.tsx:96](https://github.com/BristolMyersSquibb/blockr.core/blob/bbc4db03d9dffb489a190731272c9635938cd9a6/srcts/modules/board-action-menu/index.tsx#L96)

The module that draws the menus, as
[`MenuModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#menumodule)
has it.

#### Type Declaration

| Name | Type | Description | Defined in |
|----|----|----|----|
|  `render()` | (`__namedParameters`) =\> () =\> `void` | Draws the open menu at the anchor, and returns what core calls as the menu closes. | [srcts/modules/board-action-menu/index.tsx:101](https://github.com/BristolMyersSquibb/blockr.core/blob/bbc4db03d9dffb489a190731272c9635938cd9a6/srcts/modules/board-action-menu/index.tsx#L101) |

## edit-board

Core’s Edit board plugin, the module of the plugin class
edit_board_plugin of blockr.core, whose default export is the class
without its id, with the plugin’s `ui`, as The Edit board plugin has it
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.15>). An
app runs it unless its rows leave it out, and every frontend places it
as it places any plugin whose class has a `ui`, where core mounts it
with mountPlugin(). The guide Plugins and the basic frontend shows what
the plugin draws, and how it runs each edit and says why the store
refused one
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html>).

### api

> `const` **api**: `1` = `1`

Defined in:
[srcts/modules/edit-board/index.tsx:45](https://github.com/BristolMyersSquibb/blockr.core/blob/bbc4db03d9dffb489a190731272c9635938cd9a6/srcts/modules/edit-board/index.tsx#L45)

The major of core’s JS API that the module was built against, which core
checks as it loads the module.

------------------------------------------------------------------------

### default

> **default**: `object`

Defined in:
[srcts/modules/edit-board/index.tsx:48](https://github.com/BristolMyersSquibb/blockr.core/blob/bbc4db03d9dffb489a190731272c9635938cd9a6/srcts/modules/edit-board/index.tsx#L48)

The plugin class without its id, with its `ui`.

#### Type Declaration

| Name | Type | Description | Defined in |
|----|----|----|----|
|  `ui` | `object` | The plugin’s UI, which every frontend places as it places any plugin whose class has a `ui`. | [srcts/modules/edit-board/index.tsx:53](https://github.com/BristolMyersSquibb/blockr.core/blob/bbc4db03d9dffb489a190731272c9635938cd9a6/srcts/modules/edit-board/index.tsx#L53) |
| `ui.render()` | (`args`) =\> () =\> `void` | Mounts the component in `el`, drawing it before it returns, and returns the cleanup, which unmounts it. | [srcts/react/module.tsx:52](https://github.com/BristolMyersSquibb/blockr.core/blob/bbc4db03d9dffb489a190731272c9635938cd9a6/srcts/react/module.tsx#L52) |

## file-storage

The module of core’s storage plugin, of the plugin class
file_storage_plugin of blockr.core, whose default export is the class
without its id: its buttons save a board as a download and open an
upload, as Storage has it
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#storage>).
An app runs it unless another of its plugins is a storage plugin. It
keeps no state, so the board holds nothing for it, and it names no board
to open as the page starts. The guide Storage follows its buttons Save
and Open, from the click until the download, or until the board has
opened
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/storage.html>).

### api

> `const` **api**: `1` = `1`

Defined in:
[srcts/modules/file-storage/index.ts:25](https://github.com/BristolMyersSquibb/blockr.core/blob/bbc4db03d9dffb489a190731272c9635938cd9a6/srcts/modules/file-storage/index.ts#L25)

The major of core’s JS API that the module was built against, which core
checks as it loads the module.

------------------------------------------------------------------------

### default

> **default**: `object`

Defined in:
[srcts/modules/file-storage/index.ts:28](https://github.com/BristolMyersSquibb/blockr.core/blob/bbc4db03d9dffb489a190731272c9635938cd9a6/srcts/modules/file-storage/index.ts#L28)

The plugin class without its id, with its `storage`.

#### Type Declaration

| Name | Type | Description | Defined in |
|----|----|----|----|
|  `storage` | [`Storage`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storage) | Its storage controls, Save and Open. | [srcts/modules/file-storage/index.ts:30](https://github.com/BristolMyersSquibb/blockr.core/blob/bbc4db03d9dffb489a190731272c9635938cd9a6/srcts/modules/file-storage/index.ts#L30) |
