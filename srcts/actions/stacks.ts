// Core's board actions that create and edit a stack, and that put blocks into a
// stack or take them out of one, from the table of Core's board actions
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#cores-board-actions):
// - Create stack, on a block, on a selection that holds a block, of which it
//   takes the blocks, or on the board. Its quick action is a text row that
//   holds a name that no other stack has, which the user may change.
//   Submitting it runs add_stack of blockr.core, with the blocks, or with none on
//   the board, the name, a colour that no other stack has, and an ID that
//   CoreApi mints as the user submits it. A block that the new stack takes
//   leaves the stack that held it. It plays add_stack_role, which adds a
//   stack, while Add to stack, below, puts blocks into a stack that the board
//   holds.
//   Its advanced action is the form of a stack (./stack-form.tsx), with the
//   blocks given, or with none on the board. Core's runtime loads the form as
//   it first renders it, as it loads each advanced action of its board actions
//   (./core.ts).
// - Edit stack, on a stack. Its quick action offers Colour…, which lists the
//   stack's colour and the colours of a palette that no other stack has, and
//   Blocks…, whose choices the user ticks, the stack's blocks and those in no
//   stack, which apply as the menu closes, as blockr.dock#550 had them. Each
//   runs change_stack of blockr.core. Its advanced action is the form of a stack,
//   editing it. Renaming and removing a stack are core's Rename and Remove
//   stack. It plays edit_stack_role.
// - Add to stack, on a block or on a selection that holds a block, where no
//   stack holds one of the blocks.
//   Its quick action lists the board's stacks, which the blocks join, as
//   blockr.dock#550 had them, each with its colour as its icon and how many
//   blocks it holds at its end.
//   Each row runs change_stack of blockr.core, which puts the blocks at the end
//   of the stack.
//   It fails its offers() where the board holds no stack.
//   It has no advanced action, and plays add_to_stack_role.
// - Move to stack, on a block or on a selection that holds a block, where a
//   stack holds one of the blocks.
//   Its quick action lists the board's stacks in the way of Add to stack.
//   It leaves out a stack that holds every one of the blocks already, since
//   moving them there would change nothing.
//   Each row runs change_stack of blockr.core.
//   The stack keeps the blocks that it holds already in their places, and
//   takes the others at its end, out of the stacks that held them.
//   It fails its offers() where no stack is left.
//   It has no advanced action, and plays move_to_stack_role.
// - Remove from stack, on a block or on a selection that holds a block, where
//   a stack holds one of the blocks.
//   It asks nothing.
//   It takes the blocks out of their stacks in one step, through a change_stack
//   of blockr.core for each stack that holds one of them.
//   It plays remove_from_stack_role.
// So a menu of a block in no stack offers Add to stack, and a menu of a block
// in a stack offers Move to stack and Remove from stack.
// A selection that holds a block in a stack counts as one in a stack, whatever
// else it holds.
// The three take the category edit, since none of them removes anything from
// the board.
// Create stack, Add to stack and Move to stack carry the icon of a stack,
// Lucide's layers (./icons.ts).
// Under the board lock, all five fail their offers(), since the store refuses
// what they run.

import { CORE, suggestedName } from "../commands/index.ts";
import type { BlockId, Board, Stack, StackId } from "../types/board.ts";
import type { CoreApi } from "../types/core-api.ts";
import { blockName, interned, loadedModule, own } from "../internal/index.ts";
import type { BoardAction, CommandCall, Target } from "./actions.ts";
import { STACK, swatch } from "./icons.ts";
import { PALETTE, suggestedColor } from "./palette.ts";
import { levelItem, nameRow } from "./quick.ts";
import type { QuickLevel, QuickRow } from "./quick.ts";
import { heldBlocks } from "./targets.ts";

const CREATE_STACK = "add_stack_action";
const EDIT_STACK = "edit_stack_action";
const ADD_TO_STACK = "add_to_stack_action";
const MOVE_TO_STACK = "move_to_stack_action";
const REMOVE_FROM_STACK = "remove_from_stack_action";
const ADD_STACK = interned(CORE, "add_stack");
const CHANGE_STACK = interned(CORE, "change_stack");

export function createStackAction(): Omit<BoardAction, "package"> {
  return {
    id: CREATE_STACK,
    label: "Create stack",
    icon: STACK,
    on: ["block", "selection", "board"],
    category: "add",
    offers: (board, target, lock) => !lock.board && ("board" in target || heldBlocks(board, target).length > 0),
    quick(board, target, core) {
      const blocks = heldBlocks(board, target);
      if (!("board" in target) && blocks.length === 0) return undefined;
      const rows = [nameRow(suggestedName(Object.values(board.stacks)), (name) => newStack(core, blocks, name))];
      return blocks.length === 0 ? { rows } : { title: `New stack of ${blocksLabel(board, blocks)}`, rows };
    },
    advanced: loadedModule(async () => (await import("./stack-form.tsx")).createStackForm),
    role: "add_stack_role",
  };
}

export function editStackAction(): Omit<BoardAction, "package"> {
  return {
    id: EDIT_STACK,
    label: "Edit stack",
    on: ["stack"],
    category: "edit",
    offers: (board, target, lock) => !lock.board && heldStack(board, target) !== undefined,
    quick(board, target) {
      const held = heldStack(board, target);
      if (held === undefined) return undefined;
      const [id, stack] = held;
      return {
        rows: [
          levelItem("Colour…", { title: `Colour of ${stack.name}`, rows: colourRows(board, id, stack) }),
          levelItem("Blocks…", { title: `Blocks in ${stack.name}`, filter: true, rows: [blocksRow(board, id, stack)] }),
        ],
      };
    },
    advanced: loadedModule(async () => (await import("./stack-form.tsx")).editStackForm),
    role: "edit_stack_role",
  };
}

export function addToStackAction(): Omit<BoardAction, "package"> {
  return {
    id: ADD_TO_STACK,
    label: "Add to stack",
    icon: STACK,
    on: ["block", "selection"],
    category: "edit",
    offers: (board, target, lock) => !lock.board && joining(board, target, false) !== undefined,
    quick: (board, target) => joinLevel(board, target, false),
    role: "add_to_stack_role",
  };
}

export function moveToStackAction(): Omit<BoardAction, "package"> {
  return {
    id: MOVE_TO_STACK,
    label: "Move to stack",
    icon: STACK,
    on: ["block", "selection"],
    category: "edit",
    offers: (board, target, lock) => !lock.board && joining(board, target, true) !== undefined,
    quick: (board, target) => joinLevel(board, target, true),
    role: "move_to_stack_role",
  };
}

export function removeFromStackAction(): Omit<BoardAction, "package"> {
  return {
    id: REMOVE_FROM_STACK,
    label: "Remove from stack",
    on: ["block", "selection"],
    category: "edit",
    offers: (board, target, lock) => !lock.board && leaving(board, heldBlocks(board, target)).length > 0,
    run: (board, target) => leaving(board, heldBlocks(board, target)),
    role: "remove_from_stack_role",
  };
}

// The batch that adds a stack of the blocks under the name given, with a
// colour that no other stack has, under an ID that CoreApi mints.
function newStack(core: CoreApi, blocks: readonly BlockId[], name: string): CommandCall[] {
  return [
    {
      id: ADD_STACK,
      args: {
        id: core.mintId((id) => Object.hasOwn(core.store.board().stacks, id)),
        name,
        color: suggestedColor(Object.values(core.store.board().stacks)),
        blocks,
      },
    },
  ];
}

// The blocks that the target holds, with the board's stacks that lack one of
// them, by their IDs, which the blocks may join.
// A stack that holds every one of the blocks is left out, since joining it
// would change nothing.
// Without `stacked`, it is for Add to stack, where no stack holds one of the
// blocks.
// With `stacked`, it is for Move to stack, where a stack holds one of them.
// It gives undefined where the blocks are not of that kind, where the target
// holds no block, and where no stack is left.
function joining(
  board: Board,
  target: Target,
  stacked: boolean,
): { readonly blocks: readonly BlockId[]; readonly stacks: readonly [StackId, Stack][] } | undefined {
  const blocks = heldBlocks(board, target);
  const holds = (stack: Stack): boolean => blocks.some((block) => stack.blocks.includes(block));
  const all = Object.entries(board.stacks);
  if (blocks.length === 0 || all.some(([, stack]) => holds(stack)) !== stacked) return undefined;
  const stacks = all.filter(([, stack]) => blocks.some((block) => !stack.blocks.includes(block)));
  return stacks.length === 0 ? undefined : { blocks, stacks };
}

// The quick action of Add to stack, or with `stacked` of Move to stack: a row
// for each stack that joining() gives, with its colour as its icon and how
// many blocks it holds at its end.
// Each row puts the blocks that the stack lacks at its end, and leaves those
// that it holds in their places.
function joinLevel(board: Board, target: Target, stacked: boolean): QuickLevel | undefined {
  const joined = joining(board, target, stacked);
  if (joined === undefined) return undefined;
  const { blocks, stacks } = joined;
  return {
    title: `${stacked ? "Move" : "Add"} ${blocksLabel(board, blocks)} to`,
    rows: stacks.map(
      ([id, stack]): QuickRow => ({
        kind: "item",
        label: stack.name,
        icon: swatch(stack.color),
        detail: count(stack.blocks.length),
        pick: () => [{ id: CHANGE_STACK, args: { id, blocks: [...stack.blocks, ...blocks.filter((block) => !stack.blocks.includes(block))] } }],
      }),
    ),
  };
}

// The batch that takes the blocks out of the stacks that hold them: a
// change_stack for each such stack, with its other blocks in their order.
// It is empty where no stack holds one of the blocks.
function leaving(board: Board, blocks: readonly BlockId[]): CommandCall[] {
  return Object.entries(board.stacks)
    .filter(([, stack]) => stack.blocks.some((block) => blocks.includes(block)))
    .map(([id, stack]) => ({ id: CHANGE_STACK, args: { id, blocks: stack.blocks.filter((block) => !blocks.includes(block)) } }));
}

// The rows of Colour…: the stack's colour, which changes nothing, and each
// colour of the palette that neither the stack nor another stack has, by its
// hex.
function colourRows(board: Board, id: StackId, stack: Stack): QuickRow[] {
  const used = new Set(
    Object.entries(board.stacks)
      .filter(([other]) => other !== id)
      .map(([, other]) => other.color?.toLowerCase()),
  );
  const current = stack.color?.toLowerCase();
  return [
    { kind: "item", label: "Current", icon: swatch(stack.color), detail: stack.color === null ? "None" : stack.color.toUpperCase(), pick: () => [] },
    ...PALETTE.filter((color) => color !== current && !used.has(color)).map(
      (color): QuickRow => ({
        kind: "item",
        label: color.toUpperCase(),
        icon: swatch(color),
        pick: () => [{ id: CHANGE_STACK, args: { id, color } }],
      }),
    ),
  ];
}

// The multi of Blocks…: the stack's blocks, ticked, and the blocks in no
// stack, by their names. The stack takes the blocks ticked as the menu
// closes, in that order, so that a block that the user ticks goes last.
function blocksRow(board: Board, id: StackId, stack: Stack): QuickRow {
  const stacked = new Set(Object.values(board.stacks).flatMap((other) => other.blocks));
  const members = stack.blocks.filter((block) => Object.hasOwn(board.blocks, block));
  const free = Object.keys(board.blocks).filter((block) => !stacked.has(block));
  return {
    kind: "multi",
    label: "Blocks",
    choices: [
      ...members.map((block) => ({ id: block, label: blockName(board, block), picked: true })),
      ...free.map((block) => ({ id: block, label: blockName(board, block), picked: false })),
    ],
    apply: (picked) => [{ id: CHANGE_STACK, args: { id, blocks: [...picked] } }],
  };
}

function count(blocks: number): string {
  return blocks === 1 ? "1 block" : `${String(blocks)} blocks`;
}

// The block by its name, or how many blocks there are.
function blocksLabel(board: Board, blocks: readonly BlockId[]): string {
  const [only] = blocks;
  return blocks.length === 1 && only !== undefined ? blockName(board, only) : count(blocks.length);
}

// The stack that the target names, with its ID, where the board holds it.
function heldStack(board: Board, target: Target): [StackId, Stack] | undefined {
  if (!("stack" in target)) return undefined;
  const stack = own(board.stacks, target.stack);
  return stack === undefined ? undefined : [target.stack, stack];
}
