(function () {
  const state = {
    manifest: null,
    cohort: null,
    pathogen: null,
    investigation: null,
    phenotype: null,
    // Model family stem without pathogen / mild|severe, e.g. "ethnicity"
    modelFamily: null,
  };

  // Sticky preferences for non-cohort controls. Survives cohort (and other)
  // switches when the preferred value is temporarily unavailable — only the
  // live `state` falls back; prefs keep the last user (or default) choice.
  const prefs = {
    pathogen: null,
    investigation: null,
    phenotype: null,
    modelFamily: null,
  };

  // Dropdown order for model families (ses = IMD in UI labels).
  // `and_all_cause_*` variants use the same relative order via the suffix.
  const MODEL_FAMILY_ORDER = [
    "ethnicity",
    "ses",
    "composition",
    "ethnicity_ses",
    "ethnicity_composition",
    "ses_composition",
    "full",
  ];
  const DEFAULT_MODEL_FAMILY = "ethnicity_ses";

  // User zoom multiplier on top of fit-to-stage scale (1 = default).
  const LIGHTBOX_ZOOM_STEP = 1.2;
  const LIGHTBOX_USER_ZOOM_MIN = 0.5;
  const LIGHTBOX_USER_ZOOM_MAX = 4;
  let lightboxUserZoom = 1;

  const els = {};

  function byId(id) {
    return document.getElementById(id);
  }

  // ---------------------------------------------------------------------------
  // PLOT CAPTIONS — edit this function to change caption wording.
  // File: post_check/supplemental/dashboard/www/dashboard.js
  //
  // `info` fields available:
  //   adjustment   - "Minimally-adjusted" or "Fully-adjusted"
  //   cohort       - e.g. "Older Adults"
  //   pathogen     - e.g. "RSV"
  //   investigation- e.g. "Primary"
  //   phenotype    - e.g. "Specific" (may be hidden in UI for some selections)
  //   modelLabel   - model family name, e.g. "Ethnicity" (no Mild/Severe)
  //   modelFamily  - raw family id, e.g. "ethnicity"
  //   showPhenotype- true when phenotype is meaningful for this selection
  // ---------------------------------------------------------------------------
  function sentenceCase(text) {
    const raw = String(text ?? "");
    const keep = {
      RSV: "RSV",
      "COVID-19": "COVID-19",
      IMD: "IMD",
    };
    if (keep[raw]) return keep[raw];
    const s = raw.toLowerCase();
    return s ? s.charAt(0).toUpperCase() + s.slice(1) : "";
  }

  // Caption text cleanup — apply after assembling caption pieces.
  // - imd / Imd / IMD (as a word) -> IMD
  // - infants_subgroup -> maternally linked infants
  function polishCaptionText(text) {
    return String(text ?? "")
      .replace(/\binfants_subgroup\b/gi, "maternally linked infants")
      .replace(/\bimd\b/gi, "IMD");
  }

  function formatPlotCaption(info) {
    // Use string concatenation or ONE unbroken template literal:
    //   `text ${info.cohort} more`
    // Do not nest backticks mid-string — that breaks the whole dashboard.
    let caption =
      sentenceCase(info.investigation) +
      " analysis model estimates for " +
      info.adjustment.toLowerCase() + " " +
      info.modelLabel.toLowerCase() +
      " models for mild (A) and severe (B) outcomes in " +
      info.cohort.toLowerCase() +
      " classified by " +
      info.phenotype.toLowerCase() + " " +
      info.pathogen +
      " phenotypes. In the corresponding manuscripts, only key variables are shown (age, ethnicity and IMD), here all variables included are shown.";

    // if (info.showPhenotype) {
    //   caption += " Phenotype: " + info.phenotype + ".";
    // }
    return polishCaptionText(caption);
  }

  // Match R available_phenotypes():
  // - Primary overall respiratory: Sensitive only
  // - Primary RSV/flu/COVID: Specific + Sensitive
  // - Secondary / Sensitivity: Specific only
  function availablePhenotypes(pathogen, investigation) {
    if (
      investigation === "Primary" &&
      pathogen === "Overall Respiratory Virus"
    ) {
      return ["Sensitive"];
    }
    if (investigation === "Primary") {
      return state.manifest?.phenotypes || ["Specific", "Sensitive"];
    }
    return ["Specific"];
  }

  function phenotypeChoiceAvailable(pathogen, investigation) {
    return availablePhenotypes(pathogen, investigation).length > 1;
  }

  function effectivePhenotype() {
    const choices = availablePhenotypes(state.pathogen, state.investigation);
    if (choices.includes(state.phenotype)) {
      return state.phenotype;
    }
    return choices[0];
  }

  function selectionKey() {
    return [
      cohortCode(state.cohort),
      pathogenCode(state.pathogen),
      state.investigation,
      effectivePhenotype(),
    ].join("|");
  }

  function cohortCode(label) {
    const map = {
      "Older Adults": "older_adults",
      Adults: "adults",
      "Children and Adolescents": "children_and_adolescents",
      Infants: "infants",
      "Maternally Linked Infants": "infants_subgroup",
    };
    return map[label] || label.toLowerCase().replace(/\s+/g, "_");
  }

  function pathogenCode(label) {
    const map = {
      RSV: "rsv",
      Influenza: "flu",
      "COVID-19": "covid",
      "Overall Respiratory Virus": "overall_resp",
    };
    return map[label] || label.toLowerCase().replace(/\s+/g, "_");
  }

  // jsonlite auto_unbox turns length-1 R vectors into JSON scalars.
  function asArray(value) {
    if (value == null || value === "") return [];
    return Array.isArray(value) ? value : [value];
  }

  function validInvestigations(cohort, pathogen) {
    if (!state.manifest) return ["Primary"];
    const row = state.manifest.lookup.find(
      (entry) => entry.cohort === cohort && entry.pathogen === pathogen
    );
    const investigations = asArray(row?.investigations);
    return investigations.length ? investigations : ["Primary"];
  }

  function currentSelection() {
    if (!state.manifest) return null;
    return state.manifest.selections[selectionKey()] || null;
  }

  function updatePhenotypeVisibility() {
    const show = phenotypeChoiceAvailable(state.pathogen, state.investigation);
    els.phenotypeControl.style.display = show ? "block" : "none";
    els.furtherSection.style.display =
      state.investigation === "Primary" ? "block" : "none";
  }

  // "rsv_ethnicity_mild" -> { family: "ethnicity", severity: "mild" }
  function parseModelId(modelName) {
    if (!modelName) return null;
    const withoutPathogen = modelName.replace(/^[a-z]+_/, "");
    const match = withoutPathogen.match(/^(.*)_(mild|severe)$/);
    if (!match) {
      return { family: withoutPathogen, severity: null };
    }
    return { family: match[1], severity: match[2] };
  }

  function familyLabelFromPretty(pretty) {
    // Drop severity suffix and overall-resp "And All Cause" wording so
    // and_all_cause_* families show the same titles as pathogen counterparts
    // (option values stay and_all_cause_* for plot/manifest matching).
    const cleaned = String(pretty || "")
      .replace(/\s*\((Mild|Severe)\)\s*$/i, "")
      .replace(/^(And\s+)?All\s+Cause\s+/i, "")
      .replace(/\s+(And\s+)?All\s+Cause$/i, "")
      .trim();

    const map = {
      "Ethnicity IMD": "Ethnicity and IMD",
      "Ethnicity Composition": "Ethnicity and Composition",
      "IMD Composition": "IMD and Composition",
      Full: "Ethnicity, IMD, and Composition",
    };
    return map[cleaned] || cleaned;
  }

  // Strip overall-respiratory "and_all_cause_" prefix for ordering / matching.
  function canonicalModelFamily(family) {
    return String(family || "").replace(/^and_all_cause_/, "");
  }

  function modelFamilyOrderIndex(family) {
    const idx = MODEL_FAMILY_ORDER.indexOf(canonicalModelFamily(family));
    return idx === -1 ? MODEL_FAMILY_ORDER.length : idx;
  }

  function sortModelFamilies(families) {
    return [...families].sort((a, b) => {
      const orderDiff =
        modelFamilyOrderIndex(a.family) - modelFamilyOrderIndex(b.family);
      if (orderDiff !== 0) return orderDiff;
      return String(a.family).localeCompare(String(b.family));
    });
  }

  // Prefer exact id, then canonical twin (ethnicity_ses ↔ and_all_cause_…),
  // then default ethnicity+IMD, then first in ordered list.
  function pickModelFamily(families, preferred) {
    if (!families.length) return null;
    const ids = families.map((entry) => entry.family);

    function findCanonical(target) {
      if (!target) return null;
      if (ids.includes(target)) return target;
      const canon = canonicalModelFamily(target);
      return (
        ids.find((id) => canonicalModelFamily(id) === canon) || null
      );
    }

    return (
      findCanonical(preferred) ||
      findCanonical(DEFAULT_MODEL_FAMILY) ||
      sortModelFamilies(families)[0].family
    );
  }

  // Group mild/severe plot IDs under one dropdown family.
  function modelFamilies(selection) {
    const models = asArray(selection?.models);
    const families = new Map();

    models.forEach((model) => {
      const parsed = parseModelId(model);
      if (!parsed) return;

      if (!families.has(parsed.family)) {
        const pretty = selection.model_labels[model] || model;
        families.set(parsed.family, {
          family: parsed.family,
          label: familyLabelFromPretty(pretty),
          mild: null,
          severe: null,
        });
      }

      const entry = families.get(parsed.family);
      if (parsed.severity === "mild") entry.mild = model;
      if (parsed.severity === "severe") entry.severe = model;
    });

    return sortModelFamilies([...families.values()]);
  }

  function currentFamily(selection) {
    if (!selection || !state.modelFamily) return null;
    return (
      modelFamilies(selection).find(
        (entry) => entry.family === state.modelFamily
      ) || null
    );
  }

  function setOptions(select, options, selected) {
    if (!select) return;
    select.innerHTML = "";
    asArray(options).forEach((option) => {
      const el = document.createElement("option");
      if (typeof option === "string") {
        el.value = option;
        el.textContent = option;
      } else {
        el.value = option.value;
        el.textContent = option.label;
      }
      select.appendChild(el);
    });

    if (selected && [...select.options].some((opt) => opt.value === selected)) {
      select.value = selected;
    } else if (select.options.length > 0) {
      select.value = select.options[0].value;
    }

    syncSelectDisplay(select);
  }

  function syncSelectDisplay(select) {
    if (!select) return;
    const display = select.previousElementSibling;
    if (!display || !display.classList.contains("select-display")) return;
    const opt = select.selectedOptions[0];
    display.textContent = opt ? opt.textContent : "";
  }

  // Overlay a wrapping face so closed selects match and long labels wrap.
  function enhanceSelectWrap(select) {
    if (!select || select.dataset.wrapEnhanced === "1") return;

    const wrap = document.createElement("div");
    wrap.className = "select-wrap";

    const display = document.createElement("div");
    display.className = "select-display";
    display.setAttribute("aria-hidden", "true");

    const parent = select.parentNode;
    parent.insertBefore(wrap, select);
    wrap.appendChild(display);
    wrap.appendChild(select);

    select.dataset.wrapEnhanced = "1";
    syncSelectDisplay(select);
  }

  function enhanceAllSelectWraps() {
    [
      els.cohort,
      els.pathogen,
      els.investigation,
      els.phenotype,
      els.model,
    ].forEach(enhanceSelectWrap);
  }

  function updateModelOptions() {
    const selection = currentSelection();
    const families = modelFamilies(selection);

    if (!selection || selection.status === "missing_cache" || families.length === 0) {
      const label =
        !selection || selection.status === "missing_cache"
          ? "(cache missing — model not run yet)"
          : "(none available)";
      setOptions(els.model, [{ value: "", label: label }], "");
      state.modelFamily = null;
      return;
    }

    const options = families.map((entry) => ({
      value: entry.family,
      label: entry.label,
    }));

    const preferred = prefs.modelFamily || state.modelFamily;
    const keep = pickModelFamily(families, preferred);

    setOptions(els.model, options, keep);
    state.modelFamily = els.model.value || null;
  }

  function emptyBaseMessage(selection) {
    if (!selection || selection.status === "missing_cache") {
      return "Model results are missing for this selection (cache not found). Re-run the model scripts, then rebuild the dashboard.";
    }
    if (!asArray(selection.models).length) {
      return "Model results are missing for this selection (cache not found). Re-run the model scripts, then rebuild the dashboard.";
    }
    return "Plot image not found for this model in the cached export.";
  }

  function emptyFurtherMessage(selection) {
    if (state.investigation !== "Primary") {
      return "Fully-adjusted models are not part of this investigation.";
    }
    if (state.pathogen === "Overall Respiratory Virus") {
      return "Fully-adjusted models are not included for overall respiratory virus analyses.";
    }
    if (
      !selection ||
      selection.further_status === "missing_cache" ||
      (selection.further_status !== "ok" &&
        Object.keys(selection.further || {}).length === 0)
    ) {
      return "Fully-adjusted model caches are missing. Re-run the further model scripts, then rebuild the dashboard.";
    }
    return "Fully-adjusted plot image not found for this model in the cached export.";
  }

  function updatePlots() {
    const selection = currentSelection();
    const family = currentFamily(selection);
    const showFurther = state.investigation === "Primary";

    if (!selection || selection.status === "missing_cache" || !family) {
      renderPlotPair(els.basePlot, null, null, emptyBaseMessage(selection));
      renderPlotPair(
        els.furtherPlot,
        null,
        null,
        emptyFurtherMessage(selection)
      );
      setCaption(els.baseCaption, "Minimally-adjusted", selection, false);
      setCaption(els.furtherCaption, "Fully-adjusted", selection, false);
      return;
    }

    const baseMild = family.mild ? selection.base[family.mild] || null : null;
    const baseSevere = family.severe
      ? selection.base[family.severe] || null
      : null;
    renderPlotPair(
      els.basePlot,
      baseMild,
      baseSevere,
      emptyBaseMessage(selection)
    );
    setCaption(
      els.baseCaption,
      "Minimally-adjusted",
      selection,
      !!(baseMild || baseSevere)
    );

    const furtherMild =
      showFurther && family.mild
        ? selection.further[family.mild] || null
        : null;
    const furtherSevere =
      showFurther && family.severe
        ? selection.further[family.severe] || null
        : null;
    renderPlotPair(
      els.furtherPlot,
      furtherMild,
      furtherSevere,
      emptyFurtherMessage(selection)
    );
    setCaption(
      els.furtherCaption,
      "Fully-adjusted",
      selection,
      !!(furtherMild || furtherSevere)
    );
  }

  function setCaption(captionEl, adjustment, selection, hasPlot) {
    if (!captionEl) return;
    const family = currentFamily(selection);
    if (!hasPlot || !selection || !family) {
      captionEl.textContent = "";
      return;
    }

    captionEl.textContent = formatPlotCaption({
      adjustment: adjustment,
      cohort: state.cohort,
      pathogen: state.pathogen,
      investigation: state.investigation,
      phenotype: effectivePhenotype(),
      modelLabel: family.label,
      modelFamily: family.family,
      showPhenotype: phenotypeChoiceAvailable(
        state.pathogen,
        state.investigation
      ),
    });
  }

  function clampLightboxUserZoom(value) {
    return Math.min(
      LIGHTBOX_USER_ZOOM_MAX,
      Math.max(LIGHTBOX_USER_ZOOM_MIN, value)
    );
  }

  function updateLightboxZoomButtons() {
    if (els.lightboxZoomOut) {
      els.lightboxZoomOut.disabled =
        lightboxUserZoom <= LIGHTBOX_USER_ZOOM_MIN + 1e-9;
    }
    if (els.lightboxZoomIn) {
      els.lightboxZoomIn.disabled =
        lightboxUserZoom >= LIGHTBOX_USER_ZOOM_MAX - 1e-9;
    }
  }

  // Fit the lightbox image inside the stage for all investigations.
  // lightboxUserZoom multiplies fitScale (− / Reset / + and wheel).
  // When zoomed past the viewport, the stage scrolls (overflow: auto).
  // opts.preserveCenter: keep the visual centre when the user zooms.
  function sizeLightboxImage(opts) {
    const img = els.lightboxImg;
    const stage = els.lightboxStage;
    if (!img || !stage || !img.naturalWidth || !img.naturalHeight) return;

    const preserveCenter = !!(opts && opts.preserveCenter);
    const stageW = Math.max(stage.clientWidth, 1);
    const stageH = Math.max(stage.clientHeight, 1);
    const natW = img.naturalWidth;
    const natH = img.naturalHeight;

    const prevW = img.offsetWidth || 0;
    const prevH = img.offsetHeight || 0;
    const prevCenterX = stage.scrollLeft + stageW / 2;
    const prevCenterY = stage.scrollTop + stageH / 2;

    const fitScale = Math.min(stageW / natW, stageH / natH);
    const zoomScale = fitScale * lightboxUserZoom;
    const displayW = Math.round(natW * zoomScale);
    const displayH = Math.round(natH * zoomScale);
    const needsScroll =
      displayW > stageW + 1 || displayH > stageH + 1;

    // Top-align when content overflows so scroll starts at the plot top.
    stage.classList.toggle("is-scroll-zoom", needsScroll);

    img.style.width = displayW + "px";
    img.style.height = "auto";
    img.style.maxWidth = "none";
    img.style.maxHeight = "none";

    if (preserveCenter && prevW > 0 && prevH > 0) {
      const ratioX = displayW / prevW;
      const ratioY = displayH / prevH;
      stage.scrollLeft = Math.max(0, prevCenterX * ratioX - stageW / 2);
      stage.scrollTop = Math.max(0, prevCenterY * ratioY - stageH / 2);
    } else {
      // Start scrolled near the top-left so tall forest plots are usable immediately.
      stage.scrollTop = 0;
      stage.scrollLeft = 0;
    }

    updateLightboxZoomButtons();
  }

  function setLightboxUserZoom(nextZoom, opts) {
    lightboxUserZoom = clampLightboxUserZoom(nextZoom);
    sizeLightboxImage(opts);
  }

  function adjustLightboxUserZoom(factor) {
    setLightboxUserZoom(lightboxUserZoom * factor, { preserveCenter: true });
  }

  function resetLightboxUserZoom() {
    setLightboxUserZoom(1, { preserveCenter: false });
  }

  function ensureLightbox() {
    if (els.lightbox) return els.lightbox;

    const overlay = document.createElement("div");
    overlay.className = "plot-lightbox";
    overlay.setAttribute("role", "dialog");
    overlay.setAttribute("aria-modal", "true");
    overlay.setAttribute("aria-label", "Enlarged forest plot");

    const inner = document.createElement("div");
    inner.className = "plot-lightbox-inner";

    const toolbar = document.createElement("div");
    toolbar.className = "plot-lightbox-toolbar";

    const zoomGroup = document.createElement("div");
    zoomGroup.className = "plot-lightbox-zoom";
    zoomGroup.setAttribute("role", "group");
    zoomGroup.setAttribute("aria-label", "Zoom controls");

    const zoomOutBtn = document.createElement("button");
    zoomOutBtn.type = "button";
    zoomOutBtn.className = "plot-lightbox-zoom-btn";
    zoomOutBtn.setAttribute("aria-label", "Zoom out");
    zoomOutBtn.title = "Zoom out (−)";
    zoomOutBtn.textContent = "−";

    const zoomResetBtn = document.createElement("button");
    zoomResetBtn.type = "button";
    zoomResetBtn.className = "plot-lightbox-zoom-btn plot-lightbox-zoom-reset";
    zoomResetBtn.setAttribute("aria-label", "Reset zoom");
    zoomResetBtn.title = "Reset zoom (0)";
    zoomResetBtn.textContent = "Reset";

    const zoomInBtn = document.createElement("button");
    zoomInBtn.type = "button";
    zoomInBtn.className = "plot-lightbox-zoom-btn";
    zoomInBtn.setAttribute("aria-label", "Zoom in");
    zoomInBtn.title = "Zoom in (+)";
    zoomInBtn.textContent = "+";

    zoomGroup.appendChild(zoomOutBtn);
    zoomGroup.appendChild(zoomResetBtn);
    zoomGroup.appendChild(zoomInBtn);

    const closeBtn = document.createElement("button");
    closeBtn.type = "button";
    closeBtn.className = "plot-lightbox-close";
    closeBtn.setAttribute("aria-label", "Close enlarged plot");
    closeBtn.textContent = "×";

    toolbar.appendChild(zoomGroup);
    toolbar.appendChild(closeBtn);

    const stage = document.createElement("div");
    stage.className = "plot-lightbox-stage";

    const img = document.createElement("img");
    img.alt = "Enlarged forest plot";

    stage.appendChild(img);
    inner.appendChild(toolbar);
    inner.appendChild(stage);
    overlay.appendChild(inner);
    document.body.appendChild(overlay);

    const close = () => {
      overlay.classList.remove("is-open");
      stage.classList.remove("is-scroll-zoom");
      lightboxUserZoom = 1;
      img.removeAttribute("src");
      img.style.width = "";
      img.style.height = "";
      document.body.style.overflow = "";
    };

    closeBtn.addEventListener("click", (event) => {
      event.stopPropagation();
      close();
    });
    zoomOutBtn.addEventListener("click", (event) => {
      event.stopPropagation();
      adjustLightboxUserZoom(1 / LIGHTBOX_ZOOM_STEP);
    });
    zoomInBtn.addEventListener("click", (event) => {
      event.stopPropagation();
      adjustLightboxUserZoom(LIGHTBOX_ZOOM_STEP);
    });
    zoomResetBtn.addEventListener("click", (event) => {
      event.stopPropagation();
      resetLightboxUserZoom();
    });
    overlay.addEventListener("click", (event) => {
      if (event.target === overlay) close();
    });
    // Clicks inside the white frame (including scrollbars) should not close.
    inner.addEventListener("click", (event) => {
      event.stopPropagation();
    });
    document.addEventListener("keydown", (event) => {
      if (!overlay.classList.contains("is-open")) return;
      if (event.key === "Escape") {
        close();
        return;
      }
      // Ignore when typing in form fields.
      const tag = (event.target && event.target.tagName) || "";
      if (tag === "INPUT" || tag === "TEXTAREA" || tag === "SELECT") return;

      if (event.key === "+" || event.key === "=") {
        event.preventDefault();
        adjustLightboxUserZoom(LIGHTBOX_ZOOM_STEP);
      } else if (event.key === "-" || event.key === "_") {
        event.preventDefault();
        adjustLightboxUserZoom(1 / LIGHTBOX_ZOOM_STEP);
      } else if (event.key === "0") {
        event.preventDefault();
        resetLightboxUserZoom();
      }
    });
    stage.addEventListener(
      "wheel",
      (event) => {
        if (!overlay.classList.contains("is-open")) return;
        if (!(event.ctrlKey || event.metaKey)) return;
        event.preventDefault();
        if (event.deltaY < 0) {
          adjustLightboxUserZoom(LIGHTBOX_ZOOM_STEP);
        } else if (event.deltaY > 0) {
          adjustLightboxUserZoom(1 / LIGHTBOX_ZOOM_STEP);
        }
      },
      { passive: false }
    );
    img.addEventListener("load", () => {
      if (overlay.classList.contains("is-open")) sizeLightboxImage();
    });
    window.addEventListener("resize", () => {
      if (overlay.classList.contains("is-open")) {
        sizeLightboxImage({ preserveCenter: true });
      }
    });

    els.lightbox = overlay;
    els.lightboxInner = inner;
    els.lightboxStage = stage;
    els.lightboxImg = img;
    els.lightboxClose = close;
    els.lightboxZoomIn = zoomInBtn;
    els.lightboxZoomOut = zoomOutBtn;
    els.lightboxZoomReset = zoomResetBtn;
    return overlay;
  }

  function openLightbox(imagePath, altText) {
    ensureLightbox();
    lightboxUserZoom = 1;
    els.lightboxImg.alt = altText || "Enlarged forest plot";
    els.lightbox.classList.add("is-open");
    document.body.style.overflow = "hidden";
    // Setting src after open so layout has dimensions for sizing; if cached,
    // load may have already fired — size on next frame as a fallback.
    els.lightboxImg.src = imagePath;
    if (els.lightboxImg.complete && els.lightboxImg.naturalWidth) {
      requestAnimationFrame(() => sizeLightboxImage());
    }
  }

  function renderPane(body, imagePath, emptyMessage) {
    body.innerHTML = "";
    if (!imagePath) {
      const placeholder = document.createElement("div");
      placeholder.className = "plot-placeholder";
      placeholder.textContent = emptyMessage;
      body.appendChild(placeholder);
      return;
    }

    const placeholder = document.createElement("div");
    placeholder.className = "plot-placeholder";
    placeholder.textContent = "Loading plot...";
    body.appendChild(placeholder);

    const token = String(++renderPane.token);
    body.dataset.renderToken = token;

    const preloader = new Image();
    preloader.onload = () => {
      if (body.dataset.renderToken !== token) return;
      body.innerHTML = "";
      const img = document.createElement("img");
      img.src = imagePath;
      img.alt = "Forest plot";
      img.title = "Click to enlarge";
      img.className = "plot-zoomable";
      img.addEventListener("click", () => {
        openLightbox(imagePath, img.alt);
      });
      body.appendChild(img);
    };
    preloader.onerror = () => {
      if (body.dataset.renderToken !== token) return;
      placeholder.textContent = "Failed to load plot: " + imagePath;
    };
    preloader.src = imagePath;
  }
  renderPane.token = 0;

  function makePane(title) {
    const pane = document.createElement("div");
    pane.className = "plot-pane";

    const heading = document.createElement("div");
    heading.className = "plot-pane-title";
    heading.textContent = title;
    pane.appendChild(heading);

    const hint = document.createElement("div");
    hint.className = "plot-enlarge-hint";
    hint.textContent = "Click to enlarge";
    pane.appendChild(hint);

    const body = document.createElement("div");
    body.className = "plot-pane-body";
    pane.appendChild(body);

    return { pane, body };
  }

  function renderPlotPair(container, mildPath, severePath, emptyMessage) {
    container.innerHTML = "";
    container.classList.add("plot-pair");

    if (!mildPath && !severePath) {
      const placeholder = document.createElement("div");
      placeholder.className = "plot-placeholder";
      placeholder.textContent = emptyMessage;
      container.appendChild(placeholder);
      return;
    }

    const mild = makePane("A. Mild");
    const severe = makePane("B. Severe");
    container.appendChild(mild.pane);
    container.appendChild(severe.pane);

    renderPane(mild.body, mildPath, "Mild plot not available.");
    renderPane(severe.body, severePath, "Severe plot not available.");
  }

  function refresh() {
    // Pathogen options are global; still honour sticky if present.
    if (
      prefs.pathogen &&
      state.manifest.pathogens.includes(prefs.pathogen)
    ) {
      state.pathogen = prefs.pathogen;
    }
    setOptions(els.pathogen, state.manifest.pathogens, state.pathogen);
    state.pathogen = els.pathogen.value;

    const investigations = validInvestigations(state.cohort, state.pathogen);
    if (investigations.includes(prefs.investigation)) {
      state.investigation = prefs.investigation;
    } else if (!investigations.includes(state.investigation)) {
      state.investigation = investigations[0];
    }
    setOptions(els.investigation, investigations, state.investigation);
    state.investigation = els.investigation.value;

    const phenotypeChoices = availablePhenotypes(
      state.pathogen,
      state.investigation
    );
    if (phenotypeChoices.includes(prefs.phenotype)) {
      state.phenotype = prefs.phenotype;
    } else if (!phenotypeChoices.includes(state.phenotype)) {
      state.phenotype = phenotypeChoices[0];
    }
    setOptions(els.phenotype, phenotypeChoices, state.phenotype);
    state.phenotype = els.phenotype.value;

    updatePhenotypeVisibility();
    updateModelOptions();
    updatePlots();
  }

  function setInfoPanelOpen(open) {
    if (!els.infoBtn || !els.infoPanel) return;
    els.infoPanel.hidden = !open;
    els.infoBtn.setAttribute("aria-expanded", open ? "true" : "false");
  }

  // Place the circular `i` beside Quarto's existing page title (no custom h1).
  function placeInfoButtonBesideTitle() {
    const btn = byId("dashboard-info-btn");
    const title =
      document.querySelector("#title-block-header h1.title") ||
      document.querySelector("header.quarto-title-block h1") ||
      document.querySelector("#quarto-document-content > header h1");
    if (!btn || !title) return;

    let row = title.closest(".dashboard-title-row");
    if (!row) {
      row = document.createElement("div");
      row.className = "dashboard-title-row";
      title.parentNode.insertBefore(row, title);
      row.appendChild(title);
    }
    if (btn.parentNode !== row) {
      row.appendChild(btn);
    }
  }

  function bindInfoButton() {
    placeInfoButtonBesideTitle();
    els.infoBtn = byId("dashboard-info-btn");
    els.infoPanel = byId("dashboard-info-panel");
    if (!els.infoBtn || !els.infoPanel) return;

    els.infoBtn.addEventListener("click", (event) => {
      event.stopPropagation();
      setInfoPanelOpen(els.infoPanel.hidden);
    });

    document.addEventListener("keydown", (event) => {
      if (event.key === "Escape" && els.infoPanel && !els.infoPanel.hidden) {
        setInfoPanelOpen(false);
      }
    });

    document.addEventListener("click", (event) => {
      if (!els.infoPanel || els.infoPanel.hidden) return;
      const target = event.target;
      if (
        els.infoPanel.contains(target) ||
        els.infoBtn.contains(target)
      ) {
        return;
      }
      setInfoPanelOpen(false);
    });
  }

  function bindEvents() {
    els.cohort.addEventListener("change", () => {
      state.cohort = els.cohort.value;
      syncSelectDisplay(els.cohort);
      refresh();
    });
    els.pathogen.addEventListener("change", () => {
      state.pathogen = els.pathogen.value;
      prefs.pathogen = state.pathogen;
      syncSelectDisplay(els.pathogen);
      refresh();
    });
    els.investigation.addEventListener("change", () => {
      state.investigation = els.investigation.value;
      prefs.investigation = state.investigation;
      syncSelectDisplay(els.investigation);
      refresh();
    });
    els.phenotype.addEventListener("change", () => {
      state.phenotype = els.phenotype.value;
      prefs.phenotype = state.phenotype;
      syncSelectDisplay(els.phenotype);
      refresh();
    });
    els.model.addEventListener("change", () => {
      state.modelFamily = els.model.value || null;
      prefs.modelFamily = state.modelFamily;
      syncSelectDisplay(els.model);
      updatePlots();
    });
  }

  async function init() {
    els.cohort = byId("dashboard-cohort");
    els.pathogen = byId("dashboard-pathogen");
    els.investigation = byId("dashboard-investigation");
    els.phenotype = byId("dashboard-phenotype");
    els.model = byId("dashboard-model");
    els.phenotypeControl = byId("dashboard-phenotype-control");
    els.furtherSection = byId("dashboard-further-section");
    els.basePlot = byId("dashboard-base-plot");
    els.furtherPlot = byId("dashboard-further-plot");
    els.baseCaption = byId("dashboard-base-caption");
    els.furtherCaption = byId("dashboard-further-caption");

    if (!els.cohort || !els.pathogen || !els.model || !els.basePlot) {
      console.error("Dashboard controls not found in the page DOM.");
      return;
    }

    bindInfoButton();
    enhanceAllSelectWraps();

    // Prefer inlined window.DASHBOARD_MANIFEST (from www/data/manifest.js) so
    // unzip + double-click index.html works under file://. fetch() is blocked
    // by browsers for local JSON. HTTP serve still works via fetch fallback.
    let manifest = window.DASHBOARD_MANIFEST;
    if (!manifest) {
      let response;
      try {
        response = await fetch("www/data/manifest.json");
      } catch (err) {
        const fileProtocol = window.location.protocol === "file:";
        renderPlotPair(
          els.basePlot,
          null,
          null,
          fileProtocol
            ? "Manifest script missing. Run build_static_dashboard.R (writes www/data/manifest.js), then quarto render. After unzipping _site, open index.html."
            : "Could not load www/data/manifest.json. Serve the _site folder as the web root (paths are relative to index.html)."
        );
        console.error("Dashboard manifest fetch failed:", err);
        return;
      }
      if (!response.ok) {
        renderPlotPair(
          els.basePlot,
          null,
          null,
          "Manifest not found. Run build_static_dashboard.R, then quarto render."
        );
        return;
      }
      manifest = await response.json();
    }

    state.manifest = manifest;
    state.cohort = state.manifest.cohorts[0];
    state.pathogen = state.manifest.pathogens[0];
    state.investigation = "Primary";
    state.phenotype = "Specific";
    state.modelFamily = null;

    prefs.pathogen = state.pathogen;
    prefs.investigation = state.investigation;
    prefs.phenotype = state.phenotype;
    prefs.modelFamily = DEFAULT_MODEL_FAMILY;

    setOptions(els.cohort, state.manifest.cohorts, state.cohort);
    setOptions(els.pathogen, state.manifest.pathogens, state.pathogen);

    bindEvents();
    refresh();
  }

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", init);
  } else {
    init();
  }
})();
