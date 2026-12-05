document.addEventListener("DOMContentLoaded", () => {
  const search = document.querySelector("#desk-search");
  const category = document.querySelector("#desk-category");
  const favoriteFilter = document.querySelector("#desk-favorites");
  const cards = [...document.querySelectorAll(".curio-app-card")];
  let favorites = new Set();

  try {
    const saved = JSON.parse(sessionStorage.getItem("curio-favorites") || "[]");
    if (Array.isArray(saved)) favorites = new Set(saved);
  } catch {}

  function filter() {
    const tokens = search.value.trim().toLowerCase().split(/\s+/);
    const onlyFavorites = favoriteFilter.getAttribute("aria-pressed") === "true";
    let visible = 0;
    for (const card of cards) {
      const match =
        tokens.every((term) => card.dataset.search.toLowerCase().includes(term)) &&
        (!category.value || category.value === card.dataset.category) &&
        (!onlyFavorites || favorites.has(card.dataset.slug));
      card.hidden = !match;
      if (match) visible += 1;
    }
    document.querySelector("#desk-count").textContent = visible + (visible === 1 ? " app" : " apps");
    document.querySelector("#desk-empty").hidden = visible !== 0;
  }

  for (const card of cards) {
    const button = card.querySelector(".curio-favorite");
    const slug = card.dataset.slug;
    function reflectFavorite() {
      const active = favorites.has(slug);
      button.setAttribute("aria-pressed", String(active));
      button.firstElementChild.textContent = active ? "★" : "☆";
    }
    reflectFavorite();
    button.addEventListener("click", () => {
      if (favorites.has(slug)) favorites.delete(slug);
      else favorites.add(slug);
      try { sessionStorage.setItem("curio-favorites", JSON.stringify([...favorites])); } catch {}
      reflectFavorite();
      filter();
      if (card.hidden) favoriteFilter.focus();
    });
  }

  search.addEventListener("input", filter);
  category.addEventListener("change", filter);
  favoriteFilter.addEventListener("click", () => {
    favoriteFilter.setAttribute("aria-pressed", String(favoriteFilter.getAttribute("aria-pressed") !== "true"));
    filter();
  });
  document.addEventListener("keydown", (event) => {
    if ((event.ctrlKey || event.metaKey) && event.key.toLowerCase() === "k") {
      event.preventDefault();
      search.focus();
    }
    if (event.key === "Escape" && document.activeElement === search && search.value) {
      search.value = "";
      filter();
    }
  });
  filter();
});
