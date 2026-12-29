// Inlined by recipe_book_md(). Without JavaScript, all recipes are visible.
(function () {
  var index = document.getElementById("recipe-index");
  var statusSwitch = index.querySelector(".rc-status-switch");
  var buttons = statusSwitch.querySelectorAll("button");
  var input = index.querySelector(".rc-search");
  var chips = index.querySelectorAll(".rc-chip");
  var tiles = index.querySelectorAll(".rc-tile");
  var groups = index.querySelectorAll(".rc-index-group");
  var empty = index.querySelector(".rc-empty");
  var categories = document.querySelectorAll("section.rc-cat");
  var recipes = document.querySelectorAll("section.rc-title[data-status]");
  var status = statusSwitch.querySelector('[aria-pressed="true"]').dataset.status;
  var category = "all";

  function filterIndex() {
    var words = input.value.trim().toLowerCase().split(/\s+/).filter(Boolean);
    var shown = 0;
    tiles.forEach(function (tile) {
      var matches = tile.dataset.status === status &&
        (category === "all" || tile.dataset.category === category) &&
        words.every(function (word) { return tile.dataset.search.includes(word); });
      tile.hidden = !matches;
      if (matches) shown++;
    });
    groups.forEach(function (group) {
      group.hidden = !group.querySelector(".rc-tile:not([hidden])");
    });
    chips.forEach(function (chip) {
      chip.setAttribute("aria-pressed", chip.dataset.category === category);
    });
    empty.hidden = shown > 0;
  }

  function syncToc() {
    document.querySelectorAll("#TOC a[href^='#']").forEach(function (link) {
      var target = document.getElementById(decodeURIComponent(link.hash.slice(1)));
      if (target && target.closest("section.rc-cat")) {
        link.closest("li").hidden = Boolean(target.closest("section[hidden]"));
      }
    });
  }

  function showStatus(nextStatus) {
    status = nextStatus;
    buttons.forEach(function (button) {
      button.setAttribute("aria-pressed", button.dataset.status === status);
    });
    var available = new Set(["all"]);
    tiles.forEach(function (tile) {
      if (tile.dataset.status === status) available.add(tile.dataset.category);
    });
    chips.forEach(function (chip) {
      chip.hidden = !available.has(chip.dataset.category);
    });
    if (!available.has(category)) category = "all";
    filterIndex();

    recipes.forEach(function (recipe) {
      recipe.hidden = recipe.dataset.status !== status;
    });
    categories.forEach(function (section) {
      section.hidden = !section.querySelector("section.rc-title:not([hidden])");
    });
    syncToc();
  }

  chips.forEach(function (chip) {
    chip.addEventListener("click", function () {
      category = chip.dataset.category;
      filterIndex();
    });
  });
  input.addEventListener("input", filterIndex);
  buttons.forEach(function (button) {
    button.addEventListener("click", function () {
      showStatus(button.dataset.status);
      history.replaceState(null, "", "#" + status);
    });
  });

  // Recipe links open the matching view, including links shared with a hash.
  function fromHash() {
    var id;
    try {
      id = decodeURIComponent(location.hash.slice(1));
    } catch {
      return;
    }
    if (!id) {
      showStatus(buttons[0].dataset.status);
      return;
    }
    if (Array.from(buttons).some(function (button) { return button.dataset.status === id; })) {
      showStatus(id);
      return;
    }
    var target = document.getElementById(id);
    var recipe = target && target.closest("section.rc-title");
    if (!recipe && target && target.matches("section.rc-cat[hidden]")) {
      recipe = target.querySelector("section.rc-title");
    }
    if (recipe) {
      showStatus(recipe.dataset.status);
      target.scrollIntoView();
    }
  }

  showStatus(status);
  fromHash();
  statusSwitch.hidden = false;
  index.querySelector(".rc-toolbar").hidden = false;
  window.addEventListener("hashchange", fromHash);
  document.addEventListener("DOMContentLoaded", syncToc);
})();
