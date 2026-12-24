/**
 * Makes virtual-select show option texts as text.
 *
 * The library concatenates labels, descriptions and values into HTML. Here they
 * are isolate, variable and plot names out of a database file, which must not
 * end up as markup. Escaping them in R instead would not do: a value would come
 * back to the server escaped and match nothing there. The library's own
 * `enableSecureText` has that same fault.
 *
 * So the options keep their plain text, and only the copies the library draws
 * from are escaped.
 */

var ENTITIES = { "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" };

function escapeHtml(text) {
  return typeof text === "string"
    ? text.replace(/[&<>"']/g, function (char) { return ENTITIES[char]; })
    : text;
}

function escapedCopy(option) {
  return Object.assign({}, option, {
    label: escapeHtml(option.label),
    value: escapeHtml(option.value),
    description: escapeHtml(option.description),
  });
}

/**
 * Undoes the escaping of `<`, `>` and `&` in the choices a select is created
 * with. They travel in a <script> element, whose text the browser takes as is,
 * so a variable named "A & B" was reported back as "A &amp; B". Choices sent
 * later, by updateVirtualSelect(), are not escaped.
 */
function decodeEntities(x) {
  if (typeof x === "string") {
    return x.replace(/&lt;/g, "<").replace(/&gt;/g, ">").replace(/&amp;/g, "&");
  }
  if (Array.isArray(x)) return x.map(decodeEntities);
  if (x && typeof x === "object") {
    return Object.keys(x).reduce(function (out, key) {
      out[key] = decodeEntities(x[key]);
      return out;
    }, {});
  }
  return x;
}

function drawTextOnly(VirtualSelect) {
  var proto = VirtualSelect && VirtualSelect.prototype;
  if (!proto || proto.ptTextOnly) return;
  if (!proto.renderOptions || !proto.getSelectedOptions || !VirtualSelect.init) {
    // A new version of the library: without this, names are drawn as HTML.
    throw new Error("virtual-select-text.js does not fit this version of virtual-select");
  }
  proto.ptTextOnly = true;

  // The option list, its tooltips included: they are set in the same call.
  var renderOptions = proto.renderOptions;
  proto.renderOptions = function () {
    var options = this.visibleOptions;
    this.visibleOptions = (options || []).map(escapedCopy);
    try {
      return renderOptions.apply(this, arguments);
    } finally {
      this.visibleOptions = options;
    }
  };

  // The closed box and its tooltip, the only caller asking for full details.
  var getSelectedOptions = proto.getSelectedOptions;
  proto.getSelectedOptions = function (request) {
    var selected = getSelectedOptions.apply(this, arguments);
    return request && request.fullDetails ? selected.map(escapedCopy) : selected;
  };

  var init = VirtualSelect.init;
  VirtualSelect.init = function (config) {
    ["options", "selectedValue", "disabledOptions"].forEach(function (key) {
      if (config[key] !== undefined) config[key] = decodeEntities(config[key]);
    });
    return init.call(this, config);
  };
}

// Applied whenever the library is loaded: before this script, after it, or a
// second time with a widget added to the page later.
var library = window.VirtualSelect;
drawTextOnly(library);
Object.defineProperty(window, "VirtualSelect", {
  configurable: true,
  get: function () { return library; },
  set: function (value) {
    drawTextOnly(value);
    library = value;
  },
});
