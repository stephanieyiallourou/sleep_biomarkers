/* Offline report: selectors only choose precomputed aggregate results/assets. */
(function () {
  "use strict";
  const unique = values => [...new Set(values)];
  const asArray = value => Array.isArray(value) ? value : [value];
  const adjustment = profile => ["biomarker", "mri"].includes(profile) ? "primary" : profile;
  const labels = {
    model_specific: "Model-specific complete cases", standard_complete: "Common complete-case cohort",
    paired: "Biomarker-paired", primary: "Primary adjustment", tst_sensitivity: "TST sensitivity",
    ahi_sensitivity: "AHI sensitivity", waso_sensitivity: "WASO sensitivity",
    standard: "Conventional", hc3: "HC3", isolated: "Sensitivity only", overlay: "Compare with primary",
    p25_to_p75: "25th → 75th", p25_to_p50: "25th → 50th", p50_to_p75: "50th → 75th", all: "All contrasts"
  };
  const format = x => x == null ? "—" : Number(x).toLocaleString("en", { maximumSignificantDigits: 4 });
  const ci = (estimate, low, high) => `${format(estimate)} [${format(low)}, ${format(high)}]`;
  const csvCell = x => `"${String(x == null ? "" : x).replaceAll('"', '""')}"`;
  function toCsv(rows) {
    if (!rows.length) return "";
    const columns = unique(rows.flatMap(Object.keys));
    return [columns.map(csvCell).join(","), ...rows.map(row => columns.map(k => csvCell(row[k])).join(","))].join("\r\n");
  }
  function filterView(rows, view, comparison = false) {
    const outcomes = asArray(view.outcomes);
    return rows.filter(row => row.cohort === view.cohort && row.predictor === view.predictor &&
      row.inference_type === view.inference_type && outcomes.includes(row.outcome) &&
      row[comparison ? "sensitivity_profile" : "analysis_profile"] === view.analysis_profile);
  }
  const scatterViews = (views, enabled) => views.filter(view => view.show_points === enabled);
  // Pure functions are exported only for data-free Node tests.
  if (typeof module !== "undefined") module.exports = { adjustment, toCsv, filterView, scatterViews };
  if (typeof document === "undefined") return;

  document.addEventListener("DOMContentLoaded", () => {
    const payload = document.getElementById("report-data");
    if (!payload) return; // The data-free Quarto shell has no result payload.
    const data = JSON.parse(payload.textContent);
    let showPoints = false;
    document.getElementById("report-mode").textContent = data.report_mode === "exploration"
      ? "Exploration · 100 dpi · PNG only" : "Publication · PNG + PDF";
    const predictorLabels = Object.fromEntries(data.predictors.map(r => [r.predictor, r.predictor_label]));
    const label = value => predictorLabels[value] || labels[value] || value;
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
    function showView(parent, view, contrast) {
      const heading = element("h3", view.selection_label); parent.append(heading);
      const img = element("img", null, "report-plot");
      img.src = view.png; img.alt = `${view.selection_label}: ${label(view.predictor)}, ${label(view.inference_type)}`;
      parent.append(img);
      const downloads = element("div", null, "downloads"); parent.append(downloads);
      download(downloads, "Download PNG", view.png, `${view.plot_id}.png`);
      if (view.pdf) download(downloads, "Download PDF", view.pdf, `${view.plot_id}.pdf`);
      let rows = filterView(data.results, view);
      // Conventional downloads, like the display, do not offer HC3-only q-values.
      if (view.inference_type === "standard") rows = rows.map(({ q_value_fdr, ...rest }) => rest);
      csvDownload(downloads, rows, `${view.plot_id}_results.csv`);
      const visible = rows.filter(r => contrast === "all" || r.contrast === contrast);
      const columns = [
        ["Outcome", r => r.outcome_label], ["N", r => r.n_complete],
        ["Contrast", r => label(r.contrast)],
        ["Difference [95% CI]", r => ci(r.estimate, r.conf_low, r.conf_high)],
        ["p-value", r => format(r.p_value)]
      ];
      if (view.inference_type === "hc3") columns.push(["FDR q-value", r => format(r.q_value_fdr)]);
      table(parent, "Results", visible, columns);
      const comparisons = filterView(data.comparisons, view, true);
      if (comparisons.length) {
        const links = element("div", null, "downloads"); parent.append(links);
        csvDownload(links, comparisons, `${view.plot_id}_comparison.csv`);
        table(parent, "Matched-sample primary versus sensitivity", comparisons.filter(r => contrast === "all" || r.contrast === contrast), [
          ["Outcome", r => r.outcome_label], ["N", r => r.n_complete], ["Contrast", r => label(r.contrast)],
          ["Primary [95% CI]", r => ci(r.reference_estimate, r.reference_conf_low, r.reference_conf_high)],
          ["Primary p", r => format(r.reference_p_value)],
          ["Sensitivity [95% CI]", r => ci(r.sensitivity_estimate, r.sensitivity_conf_low, r.sensitivity_conf_high)],
          ["Sensitivity p", r => format(r.sensitivity_p_value)],
          ["Change", r => format(r.estimate_change)], ["Change / outcome SD", r => format(r.estimate_change_sd)]
        ]);
      }
    }
    const primaryState = { predictor: data.predictors[0].predictor, inference_type: "standard", contrast: "p25_to_p75" };
    function renderPrimary() {
      const root = document.getElementById("primary"), controls = root.querySelector(".controls"), contents = root.querySelector(".contents");
      controls.replaceChildren(); contents.replaceChildren();
      const views = scatterViews(data.plots, showPoints).filter(v => v.cohort === "model_specific" && adjustment(v.analysis_profile) === "primary" && v.selection.startsWith("all_") && v.plot_view === "isolated");
      for (const [key, title, options] of [
        ["predictor", "Sleep predictor", unique(views.map(v => v.predictor))],
        ["inference_type", "Inference", ["standard", "hc3"]],
        ["contrast", "Contrast", ["p25_to_p75", "p25_to_p50", "p50_to_p75", "all"]]
      ]) primaryState[key] = selector(controls, title, options, primaryState[key], value => { primaryState[key] = value; renderPrimary(); });
      views.filter(v => v.predictor === primaryState.predictor && v.inference_type === primaryState.inference_type)
        .forEach(v => showView(contents, v, primaryState.contrast));
    }
    const secondaryState = { cohort: "model_specific", adjustment: "tst_sensitivity", inference_type: "standard", plot_view: "isolated", contrast: "p25_to_p75" };
    function renderSecondary() {
      const root = document.getElementById("secondary"), controls = root.querySelector(".controls"), contents = root.querySelector(".contents");
      controls.replaceChildren(); contents.replaceChildren();
      let choices = scatterViews(data.plots, showPoints);
      const fields = [["cohort", "Cohort"], ["adjustment", "Adjustment"], ["predictor", "Sleep predictor"],
                      ["selection", "Outcome"], ["inference_type", "Inference"], ["plot_view", "Plot view"]];
      for (const [key, title] of fields) {
        const get = v => key === "adjustment" ? adjustment(v.analysis_profile) : v[key];
        let values = unique(choices.map(get));
        if (key === "inference_type") values = ["standard", "hc3"].filter(v => values.includes(v));
        const custom = key === "selection" ? Object.fromEntries(choices.map(v => [v.selection, v.selection_label])) : {};
        if (key === "plot_view" && values.length === 1) secondaryState[key] = values[0];
        else secondaryState[key] = selector(controls, title, values, secondaryState[key], value => {
          secondaryState[key] = value; renderSecondary();
        }, custom);
        choices = choices.filter(v => get(v) === secondaryState[key]);
      }
      secondaryState.contrast = selector(controls, "Contrast", ["p25_to_p75", "p25_to_p50", "p50_to_p75", "all"], secondaryState.contrast,
        value => { secondaryState.contrast = value; renderSecondary(); });
      choices.forEach(view => showView(contents, view, secondaryState.contrast));
    }
    let demographicCohort = "Overall analysis population";
    function renderDemographics() {
      const root = document.getElementById("demographics"), controls = root.querySelector(".controls"), contents = root.querySelector(".contents");
      controls.replaceChildren(); contents.replaceChildren();
      demographicCohort = selector(controls, "Cohort", unique(data.demographics.map(r => r.cohort)), demographicCohort,
        value => { demographicCohort = value; renderDemographics(); });
      const rows = data.demographics.filter(r => r.cohort === demographicCohort);
      contents.append(element("h3", `${demographicCohort} · N = ${rows[0].cohort_n}`));
      const links = element("div", null, "downloads"); contents.append(links);
      csvDownload(links, rows, `demographics_${demographicCohort.replaceAll(/[^a-zA-Z0-9_-]/g, "_")}.csv`);
      for (const section of unique(rows.map(r => r.section))) {
        table(contents, section, rows.filter(r => r.section === section), [
          ["Characteristic", r => r.label], ["Category", r => r.level || "—"],
          ["Mean (SD)", r => r.level == null ? `${format(r.mean)} (${format(r.sd)})` : "—"],
          ["Median [Q1, Q3]", r => r.level == null ? `${format(r.median)} [${format(r.q1)}, ${format(r.q3)}]` : "—"],
          ["n (%)", r => r.level == null ? "—" : `${r.n} (${format(r.percent)}%)`],
          ["Available", r => r.available], ["Missing", r => r.missing]
        ]);
      }
    }
    document.querySelectorAll("[data-tab]").forEach(button => button.addEventListener("click", () => {
      document.querySelectorAll(".report-section").forEach(section => { section.hidden = section.id !== button.dataset.tab; });
      document.querySelectorAll("[data-tab]").forEach(tab => tab.setAttribute("aria-pressed", String(tab === button)));
    }));
    document.getElementById("show-observed-points").addEventListener("change", event => {
      showPoints = event.target.checked;
      document.getElementById("points-note").hidden = !showPoints;
      renderPrimary(); renderSecondary();
    });
    renderPrimary(); renderSecondary(); renderDemographics();
  });
})();
