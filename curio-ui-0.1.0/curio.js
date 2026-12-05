(() => {
  const $ = window.jQuery;
  if ($ && window.Shiny?.inputBindings) {
    const range = new window.Shiny.InputBinding();
    function reflectValue(el) {
      el.parentElement.querySelector("[data-range-value]").textContent = el.value;
    }
    Object.assign(range, {
      find: (scope) => $(scope).find("input.curio-range"),
      getValue: (el) => Number(el.value),
      setValue: (el, value) => {
        el.value = value;
        reflectValue(el);
      },
      subscribe: (el, callback) => $(el).on("input.curioRange change.curioRange", () => {
        reflectValue(el);
        callback(true);
      }),
      unsubscribe: (el) => $(el).off(".curioRange"),
      getRatePolicy: () => ({ policy: "debounce", delay: 70 }),
      receiveMessage(el, data) {
        this.setValue(el, data.value);
        $(el).trigger("change");
      }
    });
    window.Shiny.inputBindings.register(range, "curio.range");
  }

  document.addEventListener("DOMContentLoaded", () => {
    const themeButton = document.querySelector("#curio-theme");
    if (!themeButton) return;
    function setTheme(theme, send = true) {
      document.documentElement.dataset.theme = theme;
      themeButton.textContent = theme === "dark" ? "Light theme" : "Dark theme";
      if (send && window.Shiny?.setInputValue) window.Shiny.setInputValue("curio_theme", theme);
    }
    let preference;
    try { preference = localStorage.getItem("curio-theme"); } catch {}
    setTheme(preference === "light" ? "light" : "dark", false);
    if ($) $(document).on("shiny:connected", () => setTheme(document.documentElement.dataset.theme));
    themeButton.addEventListener("click", () => {
      const next = document.documentElement.dataset.theme === "dark" ? "light" : "dark";
      setTheme(next);
      try { localStorage.setItem("curio-theme", next); } catch {}
    });
  });

  async function downloadCsv(link) {
    if (!link.getAttribute("href")) return;
    let status = link.nextElementSibling;
    if (!status?.matches("[data-curio-download-status]")) {
      status = document.createElement("span");
      status.dataset.curioDownloadStatus = "";
      status.className = "curio-help";
      status.setAttribute("role", "status");
      link.after(status);
    }
    status.textContent = "Preparing CSV…";
    try {
      // Fetch through Shinylive's worker before asking the browser to save the file.
      const response = await fetch(link.href);
      const filename = /filename="([^"]+)"/i.exec(response.headers.get("Content-Disposition") || "")?.[1];
      if (!response.ok || !filename) throw new Error("CSV response unavailable");
      const url = URL.createObjectURL(await response.blob());
      Object.assign(document.createElement("a"), {href: url, download: filename}).click();
      setTimeout(() => URL.revokeObjectURL(url), 30_000);
      status.textContent = "Download started.";
    } catch {
      status.textContent = "CSV download failed. Try again.";
    }
  }

  document.addEventListener("click", async (event) => {
    const pages = document.querySelector("[data-curio-pages]");
    const download = event.target.closest("a.shiny-download-link");
    if (pages && download) {
      event.preventDefault();
      await downloadCsv(download);
      return;
    }
    const button = event.target.closest("[data-curio-copy], [data-curio-copy-link]");
    if (!button) return;
    const link = new URL(pages ? "../" : location.href, location.href);
    link.search = "";
    link.hash = "";
    const content = button.dataset.curioCopy ?? link.href;
    const feedback = button.closest(".curio-actions").nextElementSibling;
    try {
      await navigator.clipboard.writeText(content);
      feedback.textContent = "Copied.";
    } catch {
      const field = document.createElement("textarea");
      field.value = content;
      field.readOnly = true;
      field.setAttribute("aria-label", "Text to copy");
      feedback.replaceChildren("Copy the selected text.", field);
      field.select();
    }
  });
})();
