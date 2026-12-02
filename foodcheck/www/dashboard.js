(() => {
  function jump(id) {
    const section = document.getElementById(id);
    if (!section) return;
    const reveal = () => {
      section.focus({ preventScroll: true });
      const {top} = section.getBoundingClientRect();
      if (top < 0 || top > window.innerHeight * .65) section.scrollIntoView({ block: "start" });
    };
    if (section.getClientRects().length) reveal();
    else $(document).one("shown.bs.tab", () => requestAnimationFrame(reveal));
  }
  Shiny.addCustomMessageHandler("foodcheck-jump", jump);

  let reviewId = null;
  let opener = null;
  let confirmationOpener = null;
  const layer = () => document.getElementById("review-layer");
  const sheet = () => document.getElementById("case");
  const focusClose = () => document.getElementById("close_review").focus({preventScroll: true});
  const confirmationOpen = () => Boolean(document.getElementById("shiny-modal"));

  function restoreOpener() {
    const target = opener?.isConnected && opener !== document.body ? opener :
      document.querySelector("#section .nav-link.active");
    target?.focus({preventScroll: true});
    opener = null;
  }

  function setConfirmation(active) {
    sheet().inert = active;
    sheet().setAttribute("aria-modal", String(!active));
  }

  function closeMatches(restoreFocus = false) {
    const picker = document.getElementById("candidates");
    if (!picker?.open) return;
    picker.open = false;
    if (restoreFocus) picker.querySelector("summary").focus();
  }
  Shiny.addCustomMessageHandler("foodcheck-close-matches", restoreFocus => closeMatches(restoreFocus));

  function syncReview() {
    if (!reviewId) return;
    const ready = ["compare_table", "review_actions"].every(id =>
      document.querySelector(`#${id} [data-case-id]`)?.dataset.caseId === reviewId);
    layer().classList.toggle("review-loading", !ready);
    layer().querySelector(".review-content").setAttribute("aria-busy", String(!ready));
  }

  function setReview(id) {
    const open = Boolean(id);
    const changing = reviewId !== id;
    if (!open && layer().hidden) return;
    if (open && layer().hidden) opener = document.activeElement;
    reviewId = open ? id : null;
    layer().hidden = !open;
    document.documentElement.classList.toggle("review-open", open);
    for (const element of document.querySelectorAll(".masthead, #workspace, .skip-link")) {
      element.inert = open;
    }

    if (open) {
      setConfirmation(confirmationOpen());
      if (changing) {
        closeMatches();
        layer().querySelector(".review-body").scrollTop = 0;
        confirmationOpener = null;
      }
      syncReview();
      if (!confirmationOpen()) focusClose();
    } else if (!confirmationOpen()) restoreOpener();
  }
  Shiny.addCustomMessageHandler("foodcheck-review", setReview);
  $(() => {
    const observer = new MutationObserver(syncReview);
    for (const id of ["compare_table", "review_actions"]) {
      observer.observe(document.getElementById(id), {childList: true});
    }
  });
  $(document).on("show.bs.modal", "#shiny-modal", () => {
    if (!layer().hidden) {
      confirmationOpener = document.activeElement;
      setConfirmation(true);
    }
  }).on("hidden.bs.modal", "#shiny-modal", () => {
    requestAnimationFrame(() => {
      setConfirmation(false);
      if (layer().hidden) {
        if (opener) restoreOpener();
        return;
      }
      if (confirmationOpener?.isConnected && sheet().contains(confirmationOpener)) {
        confirmationOpener.focus({preventScroll: true});
      } else focusClose();
    });
  });

  function dismissReview() {
    setReview(false);
    Shiny.setInputValue("review_closed", true, {priority: "event"});
  }
  document.addEventListener("keydown", event => {
    if (layer().hidden || confirmationOpen()) return;
    if (event.key === "Escape") {
      event.preventDefault();
      dismissReview();
    }
    if (event.key !== "Tab") return;
    const focusable = [...sheet().querySelectorAll("a[href], button, input, select, textarea, [tabindex]")]
      .filter(el => el.tabIndex >= 0 && !el.disabled && el.getClientRects().length &&
        getComputedStyle(el).visibility === "visible");
    const edge = event.shiftKey ? focusable[0] : focusable.at(-1);
    if (event.target === edge || !sheet().contains(event.target)) {
      event.preventDefault();
      (event.shiftKey ? focusable.at(-1) : focusable[0])?.focus();
    }
  });

  document.addEventListener("click", event => {
    if (event.target.closest("[data-close-review]")) dismissReview();
    const submission = event.target.closest("#pending_table tbody tr")?.querySelector("[data-review-id]");
    const candidate = event.target.closest("[data-candidate-id]");
    const scenario = event.target.closest("[data-scenario-case]");
    const quality = event.target.closest("[data-quality-nutrient]");
    const queueQuality = event.target.closest("[data-queue-nutrient]");
    const flowGroup = event.target.closest("[data-queue-flow]");
    if (submission) {
      submission.focus({preventScroll: true});
      Shiny.setInputValue("open_submission", submission.dataset.reviewId, { priority: "event" });
    }
    if (candidate) Shiny.setInputValue("explore_candidate",
      { id: candidate.dataset.candidateId, case: candidate.dataset.submissionId }, { priority: "event" });
    if (scenario) Shiny.setInputValue("scenario_case", scenario.dataset.scenarioCase, { priority: "event" });
    if (quality) Shiny.setInputValue("quality_bar_click",
      { nutrient: quality.dataset.qualityNutrient, issue: quality.dataset.qualityIssue }, { priority: "event" });
    if (queueQuality) Shiny.setInputValue("queue_quality_click",
      { nutrient: queueQuality.dataset.queueNutrient, issue: queueQuality.dataset.queueIssue }, { priority: "event" });
    if (flowGroup) Shiny.setInputValue("queue_flow_click", flowGroup.dataset.queueFlow, { priority: "event" });
    const toggle = event.target.closest(".filter-toggle");
    if (toggle) {
      const panel = document.getElementById("queue-filters");
      panel.hidden = !panel.hidden;
      toggle.setAttribute("aria-expanded", String(!panel.hidden));
    }
    const fill = event.target.closest("[data-fill-field]");
    if (fill) Shiny.setInputValue("fill_field",
      { item: fill.dataset.fillItem, field: fill.dataset.fillField }, { priority: "event" });
    const textIssue = event.target.closest("[data-text-issue]");
    if (textIssue) Shiny.setInputValue("text_issue_click", textIssue.dataset.textIssue, { priority: "event" });
  });
})();
