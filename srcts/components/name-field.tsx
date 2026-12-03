// The field that renames in place, which core offers a frontend or a plugin
// that shows a name, such as a board's, a block's or a view's.

import { useRef, useState } from "react";
import type { ReactElement } from "react";
import { TextField } from "@blockr/ui";

/** What NameField takes. */
export interface NameFieldProps {
  /** What the field edits, which names it for a screen reader, as "Board name". */
  readonly label: string;
  /** The name that the field holds as it shows. */
  readonly name: string;
  /**
   * Classes of the field in place of its own, which make it at least 10rem
   * wide. The field keeps the look of blockr.ui's text field.
   */
  readonly className?: string;
  /**
   * Called with the new name, trimmed, where the edit ends with a name that is
   * neither empty nor the name that the field showed.
   */
  readonly onSubmit: (name: string) => void;
  /**
   * Called once as the edit ends, whether or not the field submitted, with
   * whether the keyboard ended it, by Enter or Escape, rather than the field
   * losing the focus.
   * Where the keyboard ended it, the caller gives the focus back to the control
   * that opened the field, since the focus would otherwise fall to the page's
   * body as the field goes.
   */
  readonly onDone: (keyboard: boolean) => void;
}

/**
 * A field that edits a name in place, blockr.ui's TextField, which core offers
 * every frontend and plugin that renames something, so that each renames
 * alike, as core's basic frontend renames the board.
 * - The field takes the focus as it shows, with the name selected, without
 *   scrolling the page, through React Aria's autoFocus.
 *   React Aria takes the focus in an effect, so the field takes it after a menu
 *   that opened it has closed, and has freed the rest of the page, as well.
 * - Enter, or the field losing the focus, submits what it holds, unless it is
 *   the name that the field showed. Escape gives up the edit.
 * - Enter refuses an empty name, or one of spaces alone: the field stays, and
 *   says below itself that a name cannot be empty, until the user types a
 *   name. The field losing the focus gives up such a name.
 * - An Enter or an Escape that ends the composition of an input method, as for
 *   Japanese text, ends no edit.
 * - Neither Enter nor Escape goes on to the elements around the field, so that
 *   a menu or a dialog that holds it stays open, and neither does its default.
 *   So no form that holds the field submits, and no keypress that follows the
 *   Enter clicks the control that takes the focus back from the field.
 */
export function NameField({ label, name, className, onSubmit, onDone }: NameFieldProps): ReactElement {
  const [text, setText] = useState(name);
  const [refused, setRefused] = useState(false);
  const done = useRef(false);

  function finish(submit: boolean, keyboard: boolean): void {
    if (done.current) return;
    done.current = true;
    const trimmed = text.trim();
    if (submit && trimmed !== "" && trimmed !== name) onSubmit(trimmed);
    onDone(keyboard);
  }

  return (
    <TextField
      aria-label={label}
      value={text}
      autoFocus
      spellCheck="false"
      className={className ?? "bc:min-w-40"}
      isInvalid={refused}
      errorMessage="A name cannot be empty."
      onChange={(value) => {
        setText(value);
        if (value.trim() !== "") setRefused(false);
      }}
      onFocus={(event) => {
        event.target.select();
      }}
      onKeyDown={(event) => {
        if (event.key !== "Enter" && event.key !== "Escape") {
          event.continuePropagation();
          return;
        }
        // The key belongs to the input method that composes text, and goes no
        // further.
        if (event.nativeEvent.isComposing) return;
        event.preventDefault();
        if (event.key === "Escape") finish(false, true);
        else if (text.trim() === "") setRefused(true);
        else finish(true, true);
      }}
      onBlur={() => {
        finish(true, false);
      }}
    />
  );
}
