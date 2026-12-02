(function () {
  "use strict";

  const transitionHelp = {
    inherit: "Use the original smoothing method and retain any of its shape constraints.",
    linear: "Blend the adjustment multiplier linearly, without a jump at the boundaries.",
    step: "Apply the full multiplier immediately, allowing jumps at the boundaries.",
    spline: "Ease into and out of the adjustment without imposing a shape constraint.",
    increasing: "Blend smoothly and check that the resulting curve never decreases.",
    decreasing: "Blend smoothly and check that the resulting curve never increases.",
    convex: "Use a convex blend and check that slopes do not decrease.",
    concave: "Use a concave blend and check that slopes do not increase.",
    increasing_convex: "Check that the adjusted curve rises and becomes steeper.",
    increasing_concave: "Check that the adjusted curve rises and flattens.",
    decreasing_convex: "Check that the adjusted curve falls and flattens.",
    decreasing_concave: "Check that the adjusted curve falls and becomes steeper."
  };
  const transitionAliases = {
    poly: "spline", gam: "spline", mpi: "increasing", mpd: "decreasing",
    cx: "convex", cv: "concave", micx: "increasing_convex", micv: "increasing_concave",
    mdcx: "decreasing_convex", mdcv: "decreasing_concave"
  };
  window.irTransitionTooltip = function (item, escape) {
    const label = item.text ?? item.label ?? item.value;
    const help = transitionHelp[transitionAliases[item.value] ?? item.value] ?? "";
    return '<div title="' + escape(help) + '" aria-label="' +
      escape(help ? label + ": " + help : label) + '">' + escape(label) + '</div>';
  };

  window.irInstallHandles = function (plot, data) {
    if (plot.irRemoveHandles) plot.irRemoveHandles();
    if (plot.irZoomKey !== data.zoomKey) {
      plot.irZoomKey = data.zoomKey;
      plot.irXRange = null;
    }
    const overlay = document.createElement("div");
    overlay.className = "ir-plot-handles";
    plot.appendChild(overlay);
    const handles = Array.isArray(data.handles) ? data.handles : Object.values(data.handles);
    let active = null;
    const draw = function () {
      if (active || !plot._fullLayout) return;
      const {xaxis, yaxis} = plot._fullLayout;
      if (!xaxis || !yaxis) return;
      overlay.replaceChildren();
      handles.forEach(function (item) {
        const boundary = item.kind === "boundary";
        const x = xaxis.l2p(item.x);
        const y = boundary ? yaxis._length - 12 : yaxis.l2p(item.y);
        if (!Number.isFinite(x) || !Number.isFinite(y) ||
            x < 0 || x > xaxis._length || y < 0 || y > yaxis._length) return;
        const marker = document.createElement("button");
        marker.type = "button";
        marker.className = "ir-plot-handle ir-" + item.kind;
        marker.title = boundary ? "Tariff boundary: " + item.x :
          "Control point: " + item.x + ", " + item.y;
        marker.setAttribute("aria-label", marker.title);
        const place = function (px, py) {
          marker.style.left = (px + xaxis._offset) + "px";
          marker.style.top = (py + yaxis._offset) + "px";
        };
        place(x, y);
        overlay.appendChild(marker);
        const move = function (event) {
          if (!active || active.id !== event.pointerId) return;
          event.preventDefault();
          event.stopPropagation();
          active.x = Math.min(xaxis._length, Math.max(0, x + event.clientX - active.startX));
          if (boundary) {
            const left = Math.min(xaxis.l2p(item.left), xaxis.l2p(item.right));
            const right = Math.max(xaxis.l2p(item.left), xaxis.l2p(item.right));
            const gap = Math.min(1, (right - left) / 4);
            active.x = Math.min(right - gap, Math.max(left + gap, active.x));
          } else {
            active.y = Math.min(yaxis._length, Math.max(0, y + event.clientY - active.startY));
          }
          place(active.x, active.y);
        };
        const release = function (event) {
          if (!active || active.id !== event.pointerId) return;
          if (event.type === "pointerup") move(event);
          const target = active;
          target.listeners.abort();
          active = null;
          delete marker.dataset.dragging;
          place(x, y);
          if (event.type === "pointerup" && (target.x !== x || target.y !== y)) {
            Shiny.setInputValue("plot_edit", {
              token: data.token, kind: item.kind, index: item.index,
              x: xaxis.p2l(target.x), y: boundary ? null : yaxis.p2l(target.y)
            }, {priority: "event"});
          }
        };
        marker.addEventListener("pointerdown", function (event) {
          if (event.button !== 0 || active) return;
          event.preventDefault();
          event.stopPropagation();
          const listeners = new AbortController();
          active = {id: event.pointerId, startX: event.clientX, startY: event.clientY, x, y, listeners};
          marker.dataset.dragging = "true";
          const options = {capture: true, signal: listeners.signal};
          document.addEventListener("pointermove", move, options);
          document.addEventListener("pointerup", release, options);
          document.addEventListener("pointercancel", release, options);
        });
      });
    };
    const onRelayout = function (changes) {
      if (data.zoomKey && changes) {
        if (changes["xaxis.autorange"]) {
          plot.irXRange = null;
        } else if (Object.keys(changes).some(key => /^xaxis\.range/.test(key))) {
          plot.irXRange = plot._fullLayout.xaxis.range.slice();
        }
      }
      draw();
    };
    plot.on("plotly_relayout", onRelayout);
    plot.on("plotly_afterplot", draw);
    const cleanup = function () {
      overlay.remove();
      plot.removeListener("plotly_relayout", onRelayout);
      plot.removeListener("plotly_afterplot", draw);
    };
    plot.irRemoveHandles = cleanup;
    draw();
    if (plot.irXRange) {
      requestAnimationFrame(() => {
        if (!plot.offsetWidth || !plot.offsetHeight || plot.irRemoveHandles !== cleanup) return;
        const range = plot.irXRange;
        if (range && !range.every((x, i) => x === plot._fullLayout.xaxis.range[i])) {
          Plotly.relayout(plot, {"xaxis.range": range});
        }
      });
    }
  };

  function bindTable(textarea) {
    const grid = document.querySelector('.ir-edit-grid[data-input="' + textarea.id + '"]');
    if (!grid || textarea.irGrid === grid) return;
    textarea.irGrid = grid;
    const columns = grid.dataset.columns.split("|");
    const rows = function () {
      const value = textarea.value.trim();
      if (!value) return [];
      return columns.length === 1 ? value.split(/[\s,;]+/).map(x => [x]) :
        value.split(/\r?\n/).filter(x => x.trim()).map(x => x.trim().split(/[\s,;]+/));
    };
    const update = function () {
      const values = rows();
      const scroll = grid.scrollTop;
      const table = document.createElement("table");
      table.className = "table table-sm";
      const head = table.createTHead().insertRow();
      for (const column of columns) {
        const th = document.createElement("th");
        th.scope = "col";
        th.textContent = column;
        head.appendChild(th);
      }
      const body = table.createTBody();
      for (const [i, row] of values.entries()) {
        const tr = body.insertRow();
        columns.forEach(function (name, j) {
          const field = document.createElement("input");
          field.className = "form-control form-control-sm";
          field.inputMode = "decimal";
          field.value = row[j] ?? "";
          field.setAttribute("aria-label", name + ", row " + (i + 1));
          field.addEventListener("change", function () {
            const current = rows();
            if (!current[i]) return;
            current[i][j] = field.value.trim();
            textarea.value = current.map(row => row.join("\t")).join("\n");
            $(textarea).trigger("change", [true]);
          });
          tr.insertCell().appendChild(field);
        });
      }
      grid.replaceChildren(table);
      grid.scrollTop = scroll;
    };
    $(textarea).on("change.irGrid input.irGrid", function (event, fromGrid) {
      if (!fromGrid) update();
    });
    update();
  }

  function bindChips(textarea) {
    const grid = document.querySelector(".ir-break-chips");
    if (!grid || textarea.irGrid === grid) return;
    textarea.irGrid = grid;
    let active = null;
    function send(kind, previous, value) {
      Shiny.setInputValue("break_chip", {
        token: Number(grid.dataset.token), kind, previous, value
      }, {priority: "event"});
    }
    function button(label, className, title, action) {
      const el = document.createElement("button");
      el.type = "button";
      el.className = className;
      el.textContent = label;
      el.title = title;
      el.setAttribute("aria-label", title);
      el.addEventListener("click", action);
      return el;
    }
    function edit(trigger, previous) {
      if (active) active.cancel();
      const field = document.createElement("input");
      field.inputMode = "decimal";
      field.value = previous ?? "";
      field.setAttribute("aria-label", previous === null ? "New boundary" : "Edit boundary " + previous);
      field.className = "ir-break-entry";
      const cancel = () => {
        if (active?.field !== field) return;
        active = null;
        field.replaceWith(trigger);
      };
      active = {field, cancel};
      const commit = () => {
        if (active?.field !== field) return;
        const value = field.value.trim();
        cancel();
        if (value && value !== previous) send(previous === null ? "add" : "edit", previous, value);
      };
      field.addEventListener("keydown", event => {
        if (event.key === "Enter" || event.key === "Escape") {
          event.preventDefault();
          if (event.key === "Enter") commit(); else cancel();
          trigger.focus();
        }
      });
      field.addEventListener("blur", commit);
      trigger.replaceWith(field);
      field.focus();
      field.select();
    }
    function draw() {
      active = null;
      const values = textarea.value.trim().split(/[\s,;]+/).filter(Boolean);
      const items = values.map(value => {
        const chip = document.createElement("span");
        chip.className = "ir-break-chip";
        const label = String(Number(value));
        const modify = button(label, "ir-break-value", "Edit boundary " + label,
                              () => edit(modify, value));
        chip.append(modify, button("\u00d7", "ir-break-remove", "Remove boundary " + label,
                                   () => send("remove", value, null)));
        return chip;
      });
      const addChip = document.createElement("span");
      addChip.className = "ir-break-chip ir-break-add";
      const add = button("+", "ir-break-value", "Add boundary", () => edit(add, null));
      addChip.appendChild(add);
      grid.replaceChildren(...items, addChip);
    }
    $(textarea).on("change.irChips", draw);
    draw();
  }

  document.addEventListener("DOMContentLoaded", function () {
    $(document).on("shiny:bound", "textarea", function () {
      if (this.id === "breaks") bindChips(this); else bindTable(this);
    });
    document.addEventListener("click", function (event) {
      const step = event.target.closest(".ir-history-step");
      if (step) Shiny.setInputValue("step", step.dataset.step, {priority: "event"});
      const layer = event.target.closest(".ir-layer-toggle");
      if (layer) Shiny.setInputValue("curve_layer", layer.dataset.layer, {priority: "event"});
    });
    Shiny.addCustomMessageHandler("ir-copy", function (code) {
      const fallback = function () {
        setTimeout(function () {
          const node = document.getElementById("code");
          if (!node) return;
          const range = document.createRange();
          range.selectNodeContents(node);
          window.getSelection().removeAllRanges();
          window.getSelection().addRange(range);
          const copied = document.execCommand("copy");
          Shiny.setInputValue("copy_result", copied ? "R code copied." :
            "R code selected. Copy it using your browser.", {priority: "event"});
        }, 50);
      };
      if (navigator.clipboard) {
        navigator.clipboard.writeText(code).then(function () {
          Shiny.setInputValue("copy_result", "R code copied.", {priority: "event"});
        }, fallback);
      } else {
        fallback();
      }
    });
  });
}());
