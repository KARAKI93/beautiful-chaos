document.addEventListener("DOMContentLoaded", () => {
  const field = document.querySelector("[data-curio-csv]");
  if (!field) return;
  let selection = 0;
  const send = (value) => window.Shiny.setInputValue(field.dataset.curioCsv, value, {priority: "event"});
  document.querySelector("[data-curio-clear]").addEventListener("click", () => {
    selection += 1;
    field.value = "";
    send(null);
  });
  field.addEventListener("change", async () => {
    const file = field.files[0];
    if (!file) return;
    const current = ++selection;
    field.value = "";
    if (!/\.csv$/i.test(file.name)) {
      send({state: "type"});
      return;
    }
    if (file.size > Number(field.dataset.maxBytes)) {
      send({state: "size"});
      return;
    }
    send({state: "reading"});
    try {
      const text = new TextDecoder("utf-8", {fatal: true}).decode(await file.arrayBuffer());
      if (current !== selection) return;
      if (text.includes("\u0000")) {
        send({state: "encoding"});
        return;
      }
      send({state: "ready", name: file.name, text});
    } catch {
      if (current === selection) send({state: "encoding"});
    }
  });
});
