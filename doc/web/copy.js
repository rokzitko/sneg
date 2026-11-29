if (navigator.clipboard) {
  for (const button of document.querySelectorAll(".copy-code")) {
    const cell = button.closest(".input-cell");
    const code = cell.querySelector("code");
    const status = cell.querySelector("[role=status]");
    button.hidden = false;
    button.addEventListener("click", async () => {
      try {
        await navigator.clipboard.writeText(code.textContent);
        status.textContent = "Copied.";
      } catch {
        const range = document.createRange();
        range.selectNodeContents(code);
        const selection = window.getSelection();
        selection.removeAllRanges();
        selection.addRange(range);
        status.textContent = "Code selected. Use your copy shortcut.";
      }
    });
  }
}
