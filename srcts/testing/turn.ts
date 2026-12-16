// Waiting in a test for a turn of the event loop.

// Lets a turn of the event loop pass.
// By then, core has run what it put off until the work at hand was done, such
// as rendering an advanced action that a place mounted, and the promises that
// were pending have settled.
export function turn(): Promise<void> {
  return new Promise((resolve) => setTimeout(resolve, 0));
}
