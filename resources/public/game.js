(() => {
  const KEY_TO_DATA_KEY = {
    h: "h",
    ArrowLeft: "h",
    a: "h",
    j: "j",
    ArrowDown: "j",
    s: "j",
    k: "k",
    ArrowUp: "k",
    w: "k",
    l: "l",
    ArrowRight: "l",
    d: "l",
    y: "y",
    u: "u",
    b: "b",
    n: "n",
    ".": ".",
    g: "g",
    ",": "g",
    ">": ">",
    "<": "<",
  };

  const WALK_KEY_TO_DIR = {
    h: "west",
    H: "west",
    ArrowLeft: "west",
    a: "west",
    A: "west",
    j: "south",
    J: "south",
    ArrowDown: "south",
    s: "south",
    S: "south",
    k: "north",
    K: "north",
    ArrowUp: "north",
    w: "north",
    l: "east",
    L: "east",
    ArrowRight: "east",
    d: "east",
    D: "east",
    y: "nw",
    Y: "nw",
    u: "ne",
    U: "ne",
    b: "sw",
    B: "sw",
    n: "se",
    N: "se",
  };

  let walkArmed = false;

  const triggerWalk = (dir) => {
    const vp = document.getElementById("game-viewport");
    if (!vp || !window.htmx) return;
    const apiOrigin = (vp.dataset.apiOrigin || "").replace(/\/+$/, "");
    window.htmx.ajax("POST", apiOrigin + "/game/walk", {
      target: "#game-viewport",
      swap: "outerHTML",
      values: { dir },
    });
  };

  document.addEventListener("keydown", (event) => {
    const tag = event.target && event.target.tagName;
    if (tag === "INPUT" || tag === "TEXTAREA" || tag === "SELECT") {
      return;
    }

    // Pressing 'W' arms ADOM walk-mode for the next direction key
    if (event.key === "W" && !walkArmed) {
      walkArmed = true;
      event.preventDefault();
      return;
    }

    if (walkArmed) {
      walkArmed = false;
      const walkDir = WALK_KEY_TO_DIR[event.key];
      if (walkDir) {
        event.preventDefault();
        triggerWalk(walkDir);
      }
      return;
    }

    // Shift + Arrow or Shift + HJKL/YUBN immediately walks in that direction
    if (event.shiftKey && WALK_KEY_TO_DIR[event.key]) {
      event.preventDefault();
      triggerWalk(WALK_KEY_TO_DIR[event.key]);
      return;
    }

    const mapped = KEY_TO_DATA_KEY[event.key];
    if (!mapped) {
      return;
    }

    const button = document.querySelector(
      `#game-viewport button[data-key="${CSS.escape(mapped)}"]`
    );
    if (button) {
      event.preventDefault();
      button.click();
    }
  });
})();
