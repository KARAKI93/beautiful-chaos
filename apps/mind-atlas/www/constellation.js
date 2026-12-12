(() => {
  const root = document.getElementById("mind-root");
  if (!root) return;
  const [width, height] = [860, 510];
  let drag;
  const view = svg => svg.getAttribute("viewBox").split(" ").map(Number);
  function set(svg, x, y, w) {
    const h = w * height / width;
    const clip = (value, maximum) => Math.max(0, Math.min(value, maximum));
    svg.setAttribute("viewBox", [clip(x, width - w), clip(y, height - h), w, h].join(" "));
  }
  root.addEventListener("click", event => {
    const panel = event.target.closest("[data-mind-network]");
    if (!panel) return;
    const node = event.target.closest("[data-mind-node]");
    if (node) Shiny.setInputValue(panel.dataset.mindNetwork, node.dataset.mindNode, {priority: "event"});
    const tool = event.target.closest("[data-mind-view]");
    if (!tool) return;
    const svg = panel.querySelector("svg");
    const [x, y, w, h] = view(svg);
    switch (tool.dataset.mindView) {
      case "zoom-in":
      case "zoom-out": {
        const next = Math.min(width, Math.max(width / 3, w * (tool.dataset.mindView === "zoom-in" ? .75 : 1.3333333)));
        set(svg, x + (w - next) / 2, y + (h - next * height / width) / 2, next);
        break;
      }
      case "left": set(svg, x - w / 6, y, w); break;
      case "right": set(svg, x + w / 6, y, w); break;
      case "up": set(svg, x, y - h / 6, w); break;
      case "down": set(svg, x, y + h / 6, w); break;
      case "reset": set(svg, 0, 0, width); break;
    }
  });
  root.addEventListener("pointerdown", event => {
    const svg = event.target.closest(".mind-network-svg");
    if (!svg || event.target.closest("[data-mind-node]") || event.button !== 0 || view(svg)[2] === width) return;
    drag = {svg, id: event.pointerId, x: event.clientX, y: event.clientY, view: view(svg)};
    svg.setPointerCapture(event.pointerId);
  });
  root.addEventListener("pointermove", event => {
    if (!drag || drag.id !== event.pointerId) return;
    const [x, y, w] = drag.view;
    const pixels = drag.svg.getBoundingClientRect().width;
    if (pixels) set(drag.svg, x - (event.clientX - drag.x) * w / pixels, y - (event.clientY - drag.y) * w / pixels, w);
  });
  for (const type of ["pointerup", "pointercancel", "lostpointercapture"]) {
    root.addEventListener(type, event => { if (drag?.id === event.pointerId) drag = null; });
  }
})();
