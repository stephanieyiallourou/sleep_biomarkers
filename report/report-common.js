/* Shared offline-report helpers: formatting, CSV, selectors, tables, tabs. */
(function (root) {
  "use strict";
  const unique = values => [...new Set(values)];
  const asArray = value => Array.isArray(value) ? value : [value];
  const format = x => x == null ? "—" : Number(x).toLocaleString("en", { maximumSignificantDigits: 4 });
  const ci = (estimate, low, high) => `${format(estimate)} [${format(low)}, ${format(high)}]`;
  const csvCell = x => `"${String(x == null ? "" : x).replaceAll('"', '""')}"`;
  function toCsv(rows) {
    if (!rows.length) return "";
    const columns = unique(rows.flatMap(Object.keys));
    return [columns.map(csvCell).join(","), ...rows.map(row => columns.map(k => csvCell(row[k])).join(","))].join("\r\n");
  }
  // DOM helpers bound to one document and one value-labelling function.
  function createDom(document, label) {
    const urls = new Map();
    function element(tag, text, className) {
      const node = document.createElement(tag);
      if (text != null) node.textContent = text;
      if (className) node.className = className;
      return node;
    }
    function selector(parent, title, values, selected, onChange, customLabels = {}) {
      const wrapper = element("label", title);
      const select = element("select");
      for (const value of values) {
        const option = element("option", customLabels[value] || label(value));
        option.value = value;
        select.append(option);
      }
      select.value = values.includes(selected) ? selected : values[0];
      select.addEventListener("change", () => onChange(select.value));
      wrapper.append(select); parent.append(wrapper);
      return select.value;
    }
    function download(parent, title, href, filename) {
      const link = element("a", title);
      link.href = href; link.download = filename;
      parent.append(link);
    }
    function csvDownload(parent, rows, filename) {
      if (urls.has(filename)) URL.revokeObjectURL(urls.get(filename));
      const url = URL.createObjectURL(new Blob([toCsv(rows)], { type: "text/csv;charset=utf-8" }));
      urls.set(filename, url);
      download(parent, "Download CSV", url, filename);
    }
    function table(parent, title, rows, columns) {
      const wrapper = element("div", null, "table-scroll");
      const node = element("table", null, "report-table");
      node.append(element("caption", title));
      const head = element("thead"), header = element("tr");
      for (const [name] of columns) {
        const th = element("th", name); th.scope = "col"; header.append(th);
      }
      head.append(header); node.append(head);
      const body = element("tbody");
      for (const row of rows) {
        const tr = element("tr");
        for (const [, get] of columns) tr.append(element("td", get(row)));
        body.append(tr);
      }
      node.append(body); wrapper.append(node); parent.append(wrapper);
    }
    function wireTabs() {
      document.querySelectorAll("[data-tab]").forEach(button => button.addEventListener("click", () => {
        document.querySelectorAll(".report-section").forEach(section => { section.hidden = section.id !== button.dataset.tab; });
        document.querySelectorAll("[data-tab]").forEach(tab => tab.setAttribute("aria-pressed", String(tab === button)));
      }));
    }
    function demographicsTable(parent, rows) {
      for (const section of unique(rows.map(r => r.section))) {
        table(parent, section, rows.filter(r => r.section === section), [
          ["Characteristic", r => r.label], ["Category", r => r.level || "—"],
          ["Mean (SD)", r => r.level == null ? `${format(r.mean)} (${format(r.sd)})` : "—"],
          ["Median [Q1, Q3]", r => r.level == null ? `${format(r.median)} [${format(r.q1)}, ${format(r.q3)}]` : "—"],
          ["n (%)", r => r.level == null ? "—" : `${r.n} (${format(r.percent)}%)`],
          ["Available", r => r.available], ["Missing", r => r.missing]
        ]);
      }
    }
    return { element, selector, download, csvDownload, table, wireTabs, demographicsTable };
  }
  const api = { unique, asArray, format, ci, toCsv, createDom };
  if (typeof module !== "undefined") module.exports = api;
  else root.ReportCommon = api;
})(this);
