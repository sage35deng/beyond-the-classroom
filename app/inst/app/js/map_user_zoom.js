// Two jobs, used with htmlwidgets::onRender() in mod_map.R (`this` is the Leaflet map):
// 1. Report zooms the USER makes (wheel, +/- buttons, keyboard, pinch) as input$<map id>_user_zoom, so the server
//    can go up a level when the user zooms out past the current area. Zooms the app makes (flyToBounds after a
//    click, a search or a link) are never reported, so they cannot undo a drill-down.
// 2. Hold the app's moves while the map is hidden. A link that opens on the Compare tab leaves the map with no
//    size; flying there gives "Invalid LatLng (NaN, NaN)" and a street-level view. The move is kept and applied
//    once the map is visible again (back on Explore).
function (el, x) {
  var map = this;
  var hidden = function () { return !el.offsetWidth || !el.offsetHeight; };
  var pending = null;
  var fly = map.flyToBounds;
  map.flyToBounds = function (bounds, options) {
    if (hidden()) { pending = [bounds, options]; return map; }
    pending = null;
    return fly.call(map, bounds, options);
  };
  if (window.ResizeObserver) {
    new ResizeObserver(function () {
      if (hidden()) return;
      map.invalidateSize(false);
      if (pending) {
        var p = pending;
        pending = null;
        map.fitBounds(p[0], p[1]);           // no animation: the user has only just switched tabs
      }
    }).observe(el);
  }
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
