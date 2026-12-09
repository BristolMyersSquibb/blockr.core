// The pieces that core's basic frontend, its Edit board plugin and the forms
// of core's board actions draw with: the classes of their surfaces, lists,
// hints and alerts, the button that opens the menu of a board object, what the
// text fields of their forms take where they hold an identifier, the banner
// that says why an edit was refused, and what draws a form in a React root of
// its own.
// They are styled with Tailwind CSS under core's prefix. Their colours, fonts
// and radii come from blockr.ui's theme variables. Core's stylesheet leaves
// out Tailwind's reset of the page, and a browser passes its font and colour
// on to no button, so each piece sets them itself.

import { useRef, useState } from "react";
import type { ReactElement, ReactNode, RefObject } from "react";
import { flushSync } from "react-dom";
import { createRoot } from "react-dom/client";
import { Button, Icon } from "@blockr/ui";
import { MARKS, SeverityIcon } from "../card/index.ts";
import { Ellipsis } from "../icons/index.ts";
import type { Refused } from "./edits.ts";

export const classes = {
  // The board's page, in the page's colour and the colour of its text,
  // `background` and `foreground`
  // (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.2#the-defaults).
  page: "bc:bg-background bc:text-foreground",
  // What sits over the board, as a dialog or a menu does, in the colours of
  // every overlay, `popover`.
  surface: "bc:bg-popover bc:text-popover-foreground",
  // A card on the page, in the colours of a card, `card`.
  card: "bc:bg-card bc:text-card-foreground",
  heading: "bc:m-0 bc:font-sans bc:text-base bc:font-semibold",
  list: "bc:m-0 bc:grid bc:list-none bc:gap-2 bc:p-0",
  // A hint beside the fields of a form or in place of a list, in the colour
  // of secondary text, as blockr.ui draws a field's description.
  hint: "bc:m-0 bc:text-sm bc:text-muted-foreground",
  // A line that says why something cannot happen, in the colour of an error's
  // text, as blockr.ui draws a field's error.
  alert: "bc:m-0 bc:text-sm bc:text-destructive-text bc:whitespace-pre-wrap",
  // A group of controls under a legend, which takes the look of a field's
  // label, as blockr.ui draws it.
  fieldset: "bc:m-0 bc:grid bc:min-w-0 bc:gap-1 bc:border-0 bc:p-0 bc:font-sans",
  legend: "bc:mb-1 bc:p-0 bc:text-sm bc:font-medium",
} as const;

// The button that opens the menu of board actions of a board object, as a
// card of the basic frontend and a row of the Edit board plugin draw it, with
// Lucide's ellipsis as its icon, and named by the label given, as "Actions of
// Head". It is a Button of blockr.ui, which a row of React Aria's Table hears
// no press of, so that pressing it in a row does not tick the row.
// It says in aria-haspopup that it opens a menu, and in aria-expanded whether
// the menu is open, as the WAI-ARIA menu button has it
// (https://www.w3.org/WAI/ARIA/apg/patterns/menu-button/).
// A press calls `open` with the button and a closed(), for `open` to hand to
// core.boardActions.menu(). Core calls closed() when the menu closes.
// A caller that needs the button too, such as to give it the keyboard's
// focus, passes `ref`. Otherwise the button keeps a ref of its own.
export function ActionsButton({
  ref,
  label,
  open,
}: {
  ref?: RefObject<HTMLButtonElement | null>;
  label: string;
  open: (el: HTMLButtonElement, closed: () => void) => void;
}): ReactElement {
  const own = useRef<HTMLButtonElement>(null);
  const button = ref ?? own;
  const [expanded, setExpanded] = useState(false);
  return (
    <Button
      ref={button}
      variant="quiet"
      aria-label={label}
      aria-haspopup="menu"
      aria-expanded={expanded}
      onPress={() => {
        const el = button.current;
        if (el === null) return;
        // Core calls closed() within menu() if menu() opens no menu. If the
        // button's menu is open already, core closes that menu within menu()
        // too, and calls the closed() of the press that opened it. So the
        // button says that its menu is open once `open` has returned, unless
        // the closed() of this press has run by then.
        let closedAlready = false;
        open(el, () => {
          closedAlready = true;
          setExpanded(false);
        });
        setExpanded(!closedAlready);
      }}
    >
      <Icon icon={Ellipsis} />
    </Button>
  );
}

// Draws a form in the element, in a React root of its own, before it returns,
// until the function that it returns runs, as an advanced action's render()
// does.
// Within React's work, flushSync() flushes nothing, so core's dialog and the
// Edit board plugin mount an advanced action only once React has finished its
// work (../card/mounted.tsx).
export function drawForm(el: HTMLElement, form: ReactNode): () => void {
  const root = createRoot(el);
  flushSync(() => {
    root.render(form);
  });
  return () => {
    root.unmount();
  };
}

// What a text field of the forms takes where it holds an identifier rather
// than prose, which the browser then neither corrects nor capitalizes.
export const identifier = { spellCheck: "false", autoCapitalize: "none", autoCorrect: "off" } as const;

// Says why the store or the command registry refused the last edit of a
// control, close to the control, in a banner that marks an error as a card's
// banners do: the sentence that names the edit, and below it the reason, or a
// list of the reasons where there are several. A screen reader reads it out
// as it shows. It draws nothing where the edit ran.
export function Refusal({ refusal }: { refusal: Refused | null }): ReactElement | null {
  if (refusal === null) return null;
  const mark = MARKS.error;
  const { title, reasons } = refusal;
  return (
    <div
      role="alert"
      className={`bc:flex bc:items-start bc:gap-2 bc:rounded-md bc:border-0 bc:border-l-4 bc:px-3 bc:py-2 ${mark.border} ${mark.tint}`}
    >
      <span className={`bc:mt-0.5 ${mark.text}`}>
        <SeverityIcon severity="error" />
      </span>
      <div className="bc:grid bc:min-w-0 bc:flex-1 bc:gap-1 bc:text-sm bc:break-words">
        <p className={`bc:m-0 bc:font-semibold ${mark.text}`}>{title}</p>
        {reasons.length === 1 ? (
          <p className="bc:m-0 bc:whitespace-pre-wrap">{reasons[0]}</p>
        ) : (
          <ul className="bc:m-0 bc:list-disc bc:pl-5">
            {reasons.map((reason, i) => (
              <li key={i} className="bc:whitespace-pre-wrap">
                {reason}
              </li>
            ))}
          </ul>
        )}
      </div>
    </div>
  );
}
