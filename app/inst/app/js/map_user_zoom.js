// Report zooms the USER makes (wheel, +/- buttons, keyboard, pinch) as input$<map id>_user_zoom, so the server
// can go up a level when the user zooms out past the current area. Zooms the app makes (flyToBounds after a
// click, a search or a link) are never reported, so they cannot undo a drill-down.
// Used with htmlwidgets::onRender() in mod_map.R; `this` is the Leaflet map.
function (el, x) {
  var map = this;
  var userZoom = false;
  var timer = null;
  var atMin = function () { return map.getZoom() <= map.getMinZoom() + 1e-6; };
  var mark = function () {
    userZoom = true;
    clearTimeout(timer);
    timer = setTimeout(function () { userZoom = false; }, 1500);
  };
  var report = function () {
    var b = map.getBounds();
    Shiny.setInputValue(el.id + "_user_zoom", {
      west: b.getWest(), south: b.getSouth(), east: b.getEast(), north: b.getNorth(),
      zoom: map.getZoom(), at_min: atMin()
    }, {priority: "event"});
  };
  el.addEventListener("wheel", function (e) {
    mark();
    // already at the minimum zoom: Leaflet will not zoom (no zoomend), so report the attempt directly
    if (e.deltaY > 0 && atMin()) report();
  }, {passive: true});
  el.addEventListener("touchstart", function (e) { if (e.touches.length > 1) mark(); }, {passive: true});
  el.addEventListener("keydown", mark);
  el.addEventListener("click", function (e) {
    if (e.target.closest && e.target.closest(".leaflet-control-zoom")) mark();
  }, true);
  map.on("zoomend", function () {
    if (userZoom) { userZoom = false; report(); }
  });
}
