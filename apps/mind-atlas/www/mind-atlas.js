(() => {
  const reportPrefix = "beautiful-chaos:mind-atlas:report:";
  const send = (id, value) => window.Shiny.setInputValue(id, value, {priority: "event"});

  function runnerEvent(root, action) {
    const selected = root.querySelector("[data-mind-response]:checked");
    send(root.dataset.mindRunner, {
      action,
      form_id: root.dataset.formId,
      item_id: root.dataset.itemId,
      answer: selected ? Number(selected.value) : null,
      position: action === "jump" ? Number(root.querySelector("[data-mind-jump]").value) : null
    });
  }

  const reportKeys = () => Object.keys(localStorage).filter(key => key.startsWith(reportPrefix));

  function readRecord(key) {
    const value = localStorage.getItem(key);
    if (!value || value.length > 4096) return null;
    try {
      const report = JSON.parse(value);
      const fields = ["instrument_id", "instrument_name", "instrument_version", "language", "completed_at", "scoring_schema"];
      return report && fields.every(field => typeof report[field] === "string") ? report : null;
    } catch {
      return null;
    }
  }

  function showHistory(panel) {
    const target = panel.querySelector("[data-mind-history-list]");
    const status = panel.querySelector("[data-mind-history-status]");
    target.replaceChildren();
    try {
      const entries = reportKeys().map(key => ({key, report: readRecord(key)})).filter(item => item.report);
      entries.sort((a, b) => b.report.completed_at.localeCompare(a.report.completed_at));
      status.textContent = entries.length
        ? entries.length + (entries.length === 1 ? " saved report." : " saved reports.")
        : "No reports saved on this browser.";
      for (const {key, report} of entries) {
        const li = document.createElement("li");
        const title = document.createElement("strong");
        const meta = document.createElement("p");
        const open = document.createElement("button");
        title.textContent = report.instrument_name;
        const date = new Date(report.completed_at);
        meta.textContent = [report.language, report.instrument_version,
          Number.isNaN(date.valueOf()) ? report.completed_at : date.toLocaleString(), report.scoring_schema].join(" · ");
        meta.className = "curio-help";
        open.type = "button";
        open.className = "curio-button";
        open.dataset.mindSavedKey = key;
        open.textContent = "Open report";
        open.setAttribute("aria-label", "Open saved report for " + report.instrument_name);
        li.append(title, meta, open);
        target.append(li);
      }
    } catch {
      status.textContent = "Browser storage is unavailable. You can still download a report from results.";
    }
  }

  function bind() {
    const root = document.getElementById("mind-root");
    if (!root || !window.Shiny) return;

    window.Shiny.addCustomMessageHandler("mind-atlas-save", ({report, feedback}) => {
      const status = document.getElementById(feedback);
      if (!status) return;
      try {
        localStorage.setItem(reportPrefix + crypto.randomUUID(), JSON.stringify(report));
        status.textContent = "Report saved on this browser. Open Saved reports to view or delete it.";
      } catch {
        status.textContent = "The browser could not save this report. You can download it from this page.";
      }
    });

    root.addEventListener("change", event => {
      if (event.target.matches("[data-mind-response]")) {
        runnerEvent(event.target.closest("[data-mind-runner]"), "answer");
      }
    });

    root.addEventListener("click", event => {
      const action = event.target.closest("[data-mind-action]");
      if (action) runnerEvent(action.closest("[data-mind-runner]"), action.dataset.mindAction);
      const point = event.target.closest("[data-mind-radar]");
      if (point) send(point.dataset.mindRadar, point.dataset.dimension);
      const panel = event.target.closest("[data-mind-history]");
      if (!panel) return;
      const status = panel.querySelector("[data-mind-history-status]");
      if (event.target.closest("[data-mind-history-delete]")) {
        try {
          reportKeys().forEach(key => localStorage.removeItem(key));
          showHistory(panel);
          status.textContent = "Saved reports deleted from this browser.";
        } catch {
          status.textContent = "The browser could not delete saved reports.";
        }
      }
      const button = event.target.closest("[data-mind-saved-key]");
      if (button) {
        try {
          const report = readRecord(button.dataset.mindSavedKey);
          if (!report) throw new Error("Unavailable report");
          send(panel.dataset.mindHistory, report);
        } catch {
          status.textContent = "This report could not be opened.";
        }
      }
    });

    let lastHeading;
    let lastHistory;
    const updateScreen = () => {
      const heading = root.querySelector("[data-mind-focus]");
      if (heading && heading !== lastHeading) heading.focus();
      lastHeading = heading;
      const history = root.querySelector("[data-mind-history]");
      if (history && history !== lastHistory) {
        lastHistory = history;
        showHistory(history);
      }
    };
    new MutationObserver(updateScreen).observe(root, {childList: true, subtree: true});
    updateScreen();
  }

  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", bind, {once: true});
  else bind();
})();
