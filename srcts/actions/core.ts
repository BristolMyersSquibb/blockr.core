// Core's board actions, from the table of Core's board actions
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#cores-board-actions),
// in its order: Add block, Append block, Prepend block and Insert block,
// Create link, Create stack, Rename, Edit link, Edit inputs, Edit stack, Add
// to stack, Move to stack, Remove from stack, Copy block ID, Remove block,
// Remove link, Remove stack, and Remove on a selection.
// Their package is blockr.core.
// Their ids keep the names of the dock's actions, as remove_block_action, but
// for Rename, Copy block ID, Add to stack, Move to stack and Remove from
// stack, which are new.
// - Add block, Append block, Prepend block and Insert block add a block
//   through a pick in their quick actions, or through the block picker, their
//   advanced action (./add.ts).
// - Create link and Edit link add and change a link, and Create stack and Edit
//   stack a stack, through their quick actions and their advanced actions,
//   the forms of a link and of a stack (./links.ts, ./stacks.ts).
// - Add to stack puts blocks in no stack into a stack that the board holds,
//   and Move to stack does so where a stack holds one of the blocks, taking
//   them out of the stacks that held them, each through its quick action
//   alone.
//   Remove from stack takes blocks out of their stacks at once, through its
//   run() (./stacks.ts).
// - Rename, on a block or a stack, asks for the name in its quick action, a
//   text row that holds the name, which refuses an empty name. It runs core's
//   command that changes the block or the stack, change_block or
//   change_stack, with the name alone. A name that the user leaves as it was
//   runs nothing.
// - Edit inputs, on a block whose class has inputs, has an advanced action
//   alone, which lists the block's inputs, each with its source, and applies
//   the user's edits as one batch through its Apply button (./inputs.tsx). It
//   has no quick action, since moving an input would take three picks at the
//   trigger, so that its row in a menu opens its advanced action at once.
// - Copy block ID puts the block's id on the clipboard itself, and raises a
//   notification of the code `copy_failed` about the block where the browser
//   refuses (./clipboard.ts). Its row in a menu shows the block's id.
// - Remove block, Remove link and Remove stack run core's command that removes
//   what they act on.
// - Remove on a selection removes every block, link and stack of the
//   selection in one step, and leaves out what else the selection holds.
// Each but Copy block ID plays the role named after its id, as Create link,
// add_link_action, plays add_link_role (./roles.ts). Copy block ID
// plays none, since it runs no command.
// Core's runtime loads the form of each advanced action as it first renders
// it, from the board file, which core's build bundles apart
// (../build/build.ts). So the forms load the components of blockr.ui that
// they draw with only as a place first shows one of them (../internal/modules.ts).
// Copy block ID and those that remove act at once, through their run(). Those
// that add carry the icon of what they add, a block, a link or a stack.
// Add to stack and Move to stack carry the icon of a stack as well.
// Those that remove carry a bin.
// Each is an icon of Lucide's (./icons.ts).
// Under the board lock, every one but Copy block ID fails its offers(), since
// the store refuses what they run
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.11#three-locks).
// Each fails it as well where the board does not hold what it would act on,
// as where the block has left the board since the menu opened, so that no
// menu offers a board action that leads nowhere.

import { CORE } from "../commands/index.ts";
import type { Commands } from "../commands/index.ts";
import type { Board, CommandId } from "../types/board.ts";
import type { BlockRegistry } from "../types/core-api.ts";
import { classInputs, coreNotification, interned, loadedModule, own } from "../internal/index.ts";
import type { Raise } from "../internal/index.ts";
import type { BoardAction, CommandCall, Target } from "./actions.ts";
import { addingBoardActions } from "./add.ts";
import { copyText } from "./clipboard.ts";
import { TRASH } from "./icons.ts";
import { createLinkAction, editLinkAction } from "./links.ts";
import { nameRow } from "./quick.ts";
import { addToStackAction, createStackAction, editStackAction, moveToStackAction, removeFromStackAction } from "./stacks.ts";
import { blockOf, held, heldBlock } from "./targets.ts";

// What core's board actions read beyond what their functions get: what raises
// their notifications, the preflights of the command registry, and the block
// registry of the open board, as Add block lists its classes, as Create
// link's offers() tells which blocks a new link can join, and as Edit inputs'
// tells whether a block's class has inputs, since offers() gets no CoreApi.
export interface CoreParts {
  readonly raise: Raise;
  readonly preflight: Commands["preflight"];
  readonly blockRegistry: () => BlockRegistry;
}

// Core's board actions.
export function coreBoardActions(parts: CoreParts): Omit<BoardAction, "package">[] {
  const { raise } = parts;
  return [
    ...addingBoardActions(parts.blockRegistry),
    createLinkAction(parts),
    createStackAction(),
    {
      id: "rename_action",
      label: "Rename",
      on: ["block", "stack"],
      category: "edit",
      offers: (board, target, lock) => !lock.board && named(board, target) !== undefined,
      quick(board, target) {
        const object = named(board, target);
        if (object === undefined) return undefined;
        return {
          rows: [nameRow(object.name, (name) => (name === object.name ? [] : [{ id: object.command, args: { id: object.id, name } }]))],
        };
      },
      role: "rename_role",
    },
    editLinkAction(parts),
    {
      id: "edit_inputs_action",
      label: "Edit inputs",
      on: ["block"],
      category: "edit",
      offers(board, target, lock) {
        const block = blockOf(target);
        return !lock.board && block !== undefined && classInputs(board, parts.blockRegistry(), block).length > 0;
      },
      advanced: loadedModule(async () => (await import("./inputs.tsx")).editInputs),
      role: "edit_inputs_role",
    },
    editStackAction(),
    addToStackAction(),
    moveToStackAction(),
    removeFromStackAction(),
    {
      id: "copy_block_id_action",
      label: "Copy block ID",
      detail: (_board, target) => blockOf(target),
      on: ["block"],
      category: "clipboard",
      offers: (board, target) => heldBlock(board, target) !== undefined,
      async run(_board, target) {
        const block = blockOf(target);
        if (block === undefined) return undefined;
        if (!(await copyText(document, block))) {
          raise(
            coreNotification("copy_failed", "error", `The browser did not let core copy the block ID "${block}".`, {
              about: { block },
            }),
          );
        }
        return undefined;
      },
    },
    {
      id: "remove_block_action",
      label: "Remove block",
      icon: TRASH,
      on: ["block"],
      category: "remove",
      offers: (board, target, lock) => !lock.board && heldBlock(board, target) !== undefined,
      run: (_board, target) => removing(interned(CORE, "remove_block"), blockOf(target)),
      role: "remove_block_role",
    },
    {
      id: "remove_link_action",
      label: "Remove link",
      icon: TRASH,
      on: ["link"],
      category: "remove",
      offers: (board, target, lock) =>
        !lock.board && "link" in target && Object.hasOwn(board.links, target.link),
      run: (_board, target) => removing(interned(CORE, "remove_link"), "link" in target ? target.link : undefined),
      role: "remove_link_role",
    },
    {
      id: "remove_stack_action",
      label: "Remove stack",
      icon: TRASH,
      on: ["stack"],
      category: "remove",
      offers: (board, target, lock) =>
        !lock.board && "stack" in target && Object.hasOwn(board.stacks, target.stack),
      run: (_board, target) => removing(interned(CORE, "remove_stack"), "stack" in target ? target.stack : undefined),
      role: "remove_stack_role",
    },
    {
      id: "remove_selected_action",
      label: "Remove",
      icon: TRASH,
      on: ["selection"],
      category: "remove",
      offers: (board, target, lock) => !lock.board && removals(board, target).length > 0,
      run: (board, target) => removals(board, target),
      role: "remove_selected_role",
    },
  ];
}

// The block or the stack that the target names, where the board holds it,
// with its name and core's command that changes it, which renames it where
// it is given the name alone.
function named(board: Board, target: Target): { id: string; name: string; command: CommandId } | undefined {
  if ("block" in target) {
    const block = own(board.blocks, target.block);
    return block === undefined ? undefined : { id: target.block, name: block.name, command: interned(CORE, "change_block") };
  }
  if ("stack" in target) {
    const stack = own(board.stacks, target.stack);
    return stack === undefined ? undefined : { id: target.stack, name: stack.name, command: interned(CORE, "change_stack") };
  }
  return undefined;
}

// The batch that removes a block, a link or a stack by its id with the command
// given, or none without an id.
function removing(command: CommandId, id: string | undefined): CommandCall[] | undefined {
  return id === undefined ? undefined : [{ id: command, args: { id } }];
}

// The batch that removes the blocks, the links and the stacks of a selection
// that the board holds, each once. The links come first, since removing a
// block takes its links along, and a command that removed a link that the
// board no longer holds would refuse the batch.
function removals(board: Board, target: Target): CommandCall[] {
  if (!("selection" in target)) return [];
  const removing = (kind: "block" | "link" | "stack"): CommandCall[] =>
    held(board, target, kind).map((id) => ({ id: interned(CORE, `remove_${kind}`), args: { id } }));
  return [...removing("link"), ...removing("block"), ...removing("stack")];
}
