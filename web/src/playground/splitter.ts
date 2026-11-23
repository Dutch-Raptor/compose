// A draggable, keyboard-operable divider between the editor and the output pane.
//
// The divider is a focusable ARIA separator whose value is the output pane's
// share of the width, in percent. The share is stored in the `--output-share`
// custom property of the container and remembered across visits.

const STORAGE_KEY = "compose.playground.output-share";
const MIN = 20;
const MAX = 75;
const STEP = 5;

/** Makes `separator` resize the output pane of `container`. */
export function makeSplitter(separator: HTMLElement, container: HTMLElement, onResize: () => void) {
  const set = (share: number) => {
    const clamped = Math.round(Math.min(MAX, Math.max(MIN, share)));
    container.style.setProperty("--output-share", `${clamped}%`);
    separator.setAttribute("aria-valuenow", String(clamped));
    localStorage.setItem(STORAGE_KEY, String(clamped));
    onResize();
  };
  const current = () => Number(separator.getAttribute("aria-valuenow"));

  separator.setAttribute("aria-valuemin", String(MIN));
  separator.setAttribute("aria-valuemax", String(MAX));
  set(Number(localStorage.getItem(STORAGE_KEY)) || 42);

  separator.addEventListener("pointerdown", (event) => {
    separator.setPointerCapture(event.pointerId);
    const move = (moved: PointerEvent) => {
      const box = container.getBoundingClientRect();
      set(((box.right - moved.clientX) / box.width) * 100);
    };
    separator.addEventListener("pointermove", move);
    separator.addEventListener("pointerup", () => separator.removeEventListener("pointermove", move), {
      once: true,
    });
  });

  separator.addEventListener("keydown", (event) => {
    // The output pane is on the right, so moving the divider left widens it.
    const next: Record<string, number> = {
      ArrowLeft: current() + STEP,
      ArrowRight: current() - STEP,
      Home: MAX,
      End: MIN,
    };
    if (event.key in next) {
      event.preventDefault();
      set(next[event.key]);
    }
  });
}
