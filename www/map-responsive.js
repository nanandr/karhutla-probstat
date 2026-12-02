(function () {
  let resizeTimer;

  function invalidateMapSize() {
    const htmlWidgets = window.HTMLWidgets;
    if (!htmlWidgets || typeof htmlWidgets.find !== "function") return;

    const widget = htmlWidgets.find("#peta");
    if (!widget || typeof widget.getMap !== "function") return;

    const map = widget.getMap();
    if (map) map.invalidateSize({ pan: false });
  }

  function scheduleMapResize() {
    window.clearTimeout(resizeTimer);
    resizeTimer = window.setTimeout(invalidateMapSize, 150);
  }

  document.addEventListener("shown.bs.tab", scheduleMapResize);
  document.addEventListener("shiny:value", function (event) {
    if (event.target && event.target.id === "peta") scheduleMapResize();
  });
  document.addEventListener("shiny:connected", scheduleMapResize);
  window.addEventListener("resize", scheduleMapResize, { passive: true });

  if ("ResizeObserver" in window) {
    const mapElement = document.getElementById("peta");
    if (mapElement) {
      new ResizeObserver(scheduleMapResize).observe(mapElement);
    }
  }
})();
