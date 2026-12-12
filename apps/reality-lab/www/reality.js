document.addEventListener("input", event => {
  if (!event.target.matches("[data-reality-adjust]")) return;
  const svg = event.target.form.querySelector("[data-reality-scene]");
  const size = Number(event.target.value);
  if (svg.dataset.realityScene === "circles") {
    svg.querySelector("[data-reality-variable]").setAttribute("r", size / 2);
  } else {
    const end = 130 + size;
    const dx = Number(svg.dataset.rayX);
    const dy = Number(svg.dataset.rayY);
    svg.querySelector("[data-reality-shaft]").setAttribute("x2", end);
    svg.querySelector("[data-reality-fin]").setAttribute("points",
      [[end + dx, 167 - dy], [end, 167], [end + dx, 167 + dy]].map(pair => pair.join(",")).join(" "));
  }
});
