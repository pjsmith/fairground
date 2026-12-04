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

  document.addEventListener("keydown", (event) => {
    const tag = event.target && event.target.tagName;
    if (tag === "INPUT" || tag === "TEXTAREA" || tag === "SELECT") {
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
