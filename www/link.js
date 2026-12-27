// Shared brush selection between the 3D tab and the Patterns tab: a set of respondent ids, or null for "nothing selected".
// A tab publishes with set(ids, "name") and listens with on(fn); each tab ignores its own messages.
window.brushLink = {
  ids: null, subs: [],
  on: function (f) { this.subs.push(f); },
  set: function (ids, from) { this.ids = ids; this.subs.forEach(function (f) { f(ids, from); }); }
};
// "Select" buttons in the Patterns tables: data-ids is a comma list of respondent ids.
document.addEventListener("click", function (e) {
  var b = e.target.closest && e.target.closest(".selbtn");
  if (b) window.brushLink.set(new Set(b.dataset.ids.split(",").map(Number)), "table");
});
