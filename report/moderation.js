/* Offline moderation report: selectors only choose precomputed results/assets. */
(function (root) {
  "use strict";
  const common = typeof module !== "undefined" ? require("./report-common.js") : root.ReportCommon;
  const { unique, asArray, format, ci } = common;
  const labels = {
    model_specific: "Model-specific complete cases", standard_complete: "Common complete-case cohort",
    paired: "Biomarker-paired", plasma_cv: "Plasma CV < 0.2 (duplicates)", biomarker: "Primary (fluid)", mri: "Primary (MRI)",
    tst_sensitivity: "TST adjustment", ahi_sensitivity: "AHI adjustment", waso_sensitivity: "WASO adjustment",
    standard: "Conventional", hc3: "HC3",
    p25_to_p75: "25th → 75th", p25_to_p50: "25th → 50th", p50_to_p75: "50th → 75th", all: "All contrasts",
    overall: "Averaged over moderator", p10: "Moderator 10th percentile",
    p90: "Moderator 90th percentile"
  };
  const subgroupOrder = ["overall", "No", "Yes", "p10", "p90"];
  // Rows for one plot view: its moderator, cohort, profile, predictor, inference and outcomes.
  function filterView(rows, view) {
    const outcomes = asArray(view.outcomes);
    return rows.filter(row => row.moderator === view.moderator && row.cohort === view.cohort &&
      row.analysis_profile === view.analysis_profile && row.predictor === view.predictor &&
      row.inference_type === view.inference_type && outcomes.includes(row.outcome));
  }
  function orderRows(rows, outcomes) {
    const outcomeOrder = asArray(outcomes);
    return [...rows].sort((a, b) => outcomeOrder.indexOf(a.outcome) - outcomeOrder.indexOf(b.outcome) ||
      subgroupOrder.indexOf(a.subgroup) - subgroupOrder.indexOf(b.subgroup));
  }
  const scatterViews = (views, enabled) => views.filter(view => view.show_points === enabled);
  if (typeof module !== "undefined") module.exports = { filterView, orderRows, scatterViews };
  if (typeof document === "undefined") return;

  document.addEventListener("DOMContentLoaded", () => {
    const payload = document.getElementById("report-data");
    if (!payload) return; // The data-free Quarto shell has no result payload.
    const data = JSON.parse(payload.textContent);
    let showPoints = false;
    document.getElementById("report-mode").textContent = "Exploration · 150 dpi · WebP only";
    const moderatorLabels = Object.fromEntries(data.moderators.map(r => [r.moderator, r.label]));
    const predictorLabels = Object.fromEntries(data.predictors.map(r => [r.predictor, r.predictor_label]));
    const label = value => moderatorLabels[value] || predictorLabels[value] || labels[value] || value;
    const { element, selector, download, csvDownload, table, wireTabs, demographicsTable } = common.createDom(document, label);
    const subgroupLabel = row => {
      if (row.subgroup === "overall") return label("overall");
      if (row.subgroup.startsWith("p")) return `${label(row.subgroup)} (${format(row.moderator_value)})`;
      return `${label(row.moderator)}: ${row.subgroup}`;
    };
    // Plots always show conventional bands; the inference selector applies to tables.
    function showView(parent, view, contrast, inference) {
      parent.append(element("h3", view.selection_label));
      const img = element("img", null, "report-plot");
      img.src = view.image;
      img.alt = `${view.selection_label} by ${label(view.moderator)}: ${label(view.predictor)}, conventional bands`;
      parent.append(img);
      const downloads = element("div", null, "downloads"); parent.append(downloads);
      download(downloads, `Download ${view.image_format.toUpperCase()}`, view.image, `${view.plot_id}.${view.image_format}`);
      const rows = orderRows(filterView(data.results, { ...view, inference_type: inference }), view.outcomes);
      csvDownload(downloads, rows, `${view.plot_id}_${inference}_results.csv`);
      const visible = rows.filter(r => contrast === "all" || r.contrast === contrast);
      table(parent, `Sleep contrasts by moderator (${label(inference)} inference)`, visible, [
        ["Outcome", r => r.outcome_label], ["Moderator level", subgroupLabel],
        ["N", r => r.n_complete], ["Subgroup N", r => r.subgroup === "overall" || r.n_subgroup == null ? "—" : r.n_subgroup],
        ["Contrast", r => label(r.contrast)],
        ["Difference [95% CI]", r => ci(r.estimate, r.conf_low, r.conf_high)],
        ["p-value", r => format(r.p_value)], ["Interaction p", r => format(r.interaction_p)]
      ]);
    }
    const state = { moderator: data.moderators[0].moderator, cohort: "model_specific", analysis_profile: "biomarker",
                    inference_type: "standard", contrast: "p25_to_p75" };
    function renderModeration() {
      const rootNode = document.getElementById("moderation");
      const controls = rootNode.querySelector(".controls"), contents = rootNode.querySelector(".contents");
      controls.replaceChildren(); contents.replaceChildren();
      let choices = scatterViews(data.plots, showPoints);
      const fields = [["moderator", "Moderator"], ["cohort", "Cohort"], ["analysis_profile", "Adjustment"],
                      ["predictor", "Sleep predictor"], ["selection", "Outcomes"]];
      for (const [key, title] of fields) {
        const values = unique(choices.map(v => v[key]));
        const custom = key === "selection" ? Object.fromEntries(choices.map(v => [v.selection, v.selection_label])) : {};
        state[key] = selector(controls, title, values, state[key], value => { state[key] = value; renderModeration(); }, custom);
        choices = choices.filter(v => v[key] === state[key]);
      }
      state.inference_type = selector(controls, "Table inference", ["standard", "hc3"], state.inference_type,
        value => { state.inference_type = value; renderModeration(); });
      state.contrast = selector(controls, "Contrast", ["p25_to_p75", "p25_to_p50", "p50_to_p75", "all"], state.contrast,
        value => { state.contrast = value; renderModeration(); });
      choices.forEach(view => showView(contents, view, state.contrast, state.inference_type));
    }
    let demographicCohort = "Overall analysis population";
    function renderDemographics() {
      const rootNode = document.getElementById("demographics");
      const controls = rootNode.querySelector(".controls"), contents = rootNode.querySelector(".contents");
      controls.replaceChildren(); contents.replaceChildren();
      demographicCohort = selector(controls, "Cohort", unique(data.demographics.map(r => r.cohort)), demographicCohort,
        value => { demographicCohort = value; renderDemographics(); });
      const rows = data.demographics.filter(r => r.cohort === demographicCohort);
      contents.append(element("h3", `${demographicCohort} · N = ${rows[0].cohort_n}`));
      const links = element("div", null, "downloads"); contents.append(links);
      csvDownload(links, rows, `demographics_${demographicCohort.replaceAll(/[^a-zA-Z0-9_-]/g, "_")}.csv`);
      demographicsTable(contents, rows);
    }
    wireTabs();
    document.getElementById("show-observed-points").addEventListener("change", event => {
      showPoints = event.target.checked;
      document.getElementById("points-note").hidden = !showPoints;
      renderModeration();
    });
    renderModeration(); renderDemographics();
  });
})(this);
