(() => {
  const root = document.getElementById("sean-career-gantt");
  if (!root) return;
  const ticks = root.querySelector(".career-ticks");
  const graph = root.querySelector(".career-rows");
  const legend = root.querySelector(".career-legend");
  const detailSlot = root.querySelector(".career-detail-slot");
  const detail = root.querySelector(".career-detail");
  const detailTitle = detail.querySelector("h3");
  const detailDate = detail.querySelector(".career-detail-heading p");
  const detailCitation = detail.querySelector(".career-citation");
  const detailText = detail.querySelector(".career-description");
  const announcement = root.querySelector("[aria-live]");
  const timelineStart = "2015-09";
  const timelineEnd = "2026-12";
  const axis = [
    [timelineStart, "2015"], ["2018-01", "2018", true], ["2020-01", "2020"],
    ["2022-01", "2022", true], ["2024-01", "2024", true],
    [timelineEnd, "Present"]
  ];
  const gridDates = [timelineStart, ...Array.from({length: 11}, (_, i) => `${2016 + i}-01`), timelineEnd];
  const groups = [
    {
      label: "Education",
      color: "var(--career-education)",
      entries: [
        {
          id: "nc-state",
          title: "B.S. in Mathematics",
          organization: "NC State University",
          compact: ["B.S. Math", "NC State"],
          start: "2015-09", end: "2019-05"
        },
        {
          id: "unc",
          title: "M.A.T. in Secondary Mathematics",
          shortTitle: "M.A.T. Secondary Math",
          organization: "UNC–Chapel Hill",
          compact: ["M.A.T. Math", "UNC"],
          start: "2019-05", end: "2020-09",
          description: "I trained to teach secondary mathematics and studied how teachers supported collaboration and critical thinking during the shift to online learning."
        },
        {
          id: "ucla-ms",
          title: "M.S. in Applied Statistics & Data Science",
          shortTitle: "M.S. Applied Statistics",
          organization: "UCLA",
          compact: ["M.S. Statistics", "UCLA"],
          start: "2023-09", end: "2025-03",
          description: "For my master’s thesis I tested whether K–12 disciplinary incidents cluster over time. I received the UCLA Statistics Outstanding Masters Student Award in 2025."
        },
        {
          id: "ucla-phd",
          title: "Ph.D. in Statistics",
          organization: "UCLA",
          compact: ["Ph.D. Statistics", "UCLA"],
          start: "2025-03",
          description: "I develop statistical methods to distinguish local transmission from spread between places in infectious disease models. Expected graduation in 2028."
        }
      ]
    },
    {
      label: "Teaching & research",
      color: "var(--career-teaching)",
      entries: [
        {
          id: "secondary-teaching",
          title: "Mathematics & Physics Teacher",
          shortTitle: "Math & Physics Teacher",
          organization: "Secondary schools",
          compact: ["Math & Physics", "High school"],
          start: "2019-08", end: "2025-08",
          description: "I taught high school mathematics and physics, advised students, and developed curricula across several schools. My courses included AP Calculus AB & BC, IB Interpretation & Application, Algebra I & II, Geometry, AP Pre-Calculus, Statistics, and Physics."
        },
        {
          id: "ucla-research-teaching",
          title: "Grad Student Researcher & Teaching Assistant",
          organization: "UCLA",
          compact: ["Grad Student Researcher & Teaching Assistant", "UCLA"],
          start: "2023-09",
          description: "I serve as a teaching assistant for undergraduate and graduate statistics courses. As a graduate student researcher, I analyze teacher and student survey responses from the IDS curriculum using vector embeddings and factor analysis."
        }
      ]
    },
    {
      label: "Industry",
      color: "var(--career-industry)",
      entries: [
        {
          id: "blueblade",
          title: "Principal AI Architect",
          organization: "Blueblade",
          compact: ["Principal AI Architect", "Blueblade"],
          start: "2025-06",
          description: "I build AI systems that turn government regulations into structured, validated compliance data."
        }
      ]
    }
  ];
  const milestones = [
    {
      id: "unc-research",
      role: "unc",
      label: "Teaching Capstone",
      labelAfter: true,
      title: "University of North Carolina at Chapel Hill Research Project",
      date: "2020-06",
      citation: "Assessing Collaboration and Critical Thinking Opportunities in Online Learning at the Secondary Level",
      description: "I collected survey and interview data from 36 secondary-school instructors during the shift to online learning. I examined how group work and student participation related to collaboration and critical thinking."
    },
    {
      id: "advanced-studies-institute",
      role: "ucla-ms",
      label: "NSF Award",
      title: "Advanced Studies Institute in Mathematics of Data Science & Machine Learning",
      date: "2024-01",
      citation: "National Science Foundation–sponsored research program in Uzbekistan",
      description: "I received travel support to attend a workshop on model-based clustering, Hawkes processes, benign overfitting, generalization, double descent, and mirror descent."
    },
    {
      id: "ucla-thesis",
      role: "ucla-ms",
      label: "Thesis",
      title: "UCLA Master’s Thesis",
      date: "2025",
      plotDate: "2025-03",
      citation: "Mulherin, S. (2025). Testing for Causal Clustering in K-12 Student Discipline. M.S. thesis, University of California, Los Angeles.",
      description: "I used likelihood-ratio tests based on information gain to compare Neyman–Scott and Hawkes models of K–12 disciplinary records from 2016 to 2023. Seven of the twelve school-year combinations showed statistically significant evidence of causal triggering. The results depended strongly on the frequency and magnitude of events."
    },
    {
      id: "oral-exam",
      role: "ucla-phd",
      label: "PhD Oral Exam",
      title: "UCLA Oral Exam",
      date: "2026-02",
      citation: "Spatial-Temporal Hawkes Models of Infectious Disease Transmission with Covariates",
      description: "I passed my UCLA oral exam on February 9, 2026. I presented preliminary work on spatiotemporal Hawkes models for infectious disease transmission and outlined my dissertation research plan."
    },
    {
      id: "hawkes-submission",
      role: "ucla-phd",
      label: "AOAS Paper Submission",
      title: "Research manuscript on infectious disease transmission",
      date: "2026-07",
      citation: "Mulherin, S., and Schoenberg, F. (2026). “Mitigating Spurious Cross-Excitation in Spatial-Temporal Hawkes Models of Infectious Disease Transmission.” Manuscript submitted to The Annals of Applied Statistics, July 2026.",
      description: "We developed a way to estimate local and cross-location effects separately in multivariate Hawkes models. We evaluated the method in simulations and applied it to U.S. COVID-19 incidence in 2020."
    },
    {
      id: "blueblade-full-time",
      role: "blueblade",
      label: "Full time",
      title: "Started full time at Blueblade",
      date: "2026-06",
      description: "I transitioned to full-time work as Principal AI Architect at Blueblade."
    }
  ];
  const months = new Intl.DateTimeFormat("en-US", {
    month: "short", year: "numeric", timeZone: "UTC"
  });
  const rows = new Map();
  let selected;

  function monthIndex(date) {
    const [year, month] = date.split("-").map(Number);
    return year * 12 + month - 1;
  }

  function position(date) {
    return 100 * (monthIndex(date) - monthIndex(timelineStart))
      / (monthIndex(timelineEnd) - monthIndex(timelineStart));
  }

  function dateText(date) {
    return date.includes("-") ? months.format(new Date(`${date}-01T00:00:00Z`)) : date;
  }

  function element(tag, className, text) {
    const node = document.createElement(tag);
    node.className = className;
    if (text) node.textContent = text;
    return node;
  }

  function select(id, action) {
    const current = rows.get(id);
    if (!current) return;
    if (id !== selected) {
      const previous = rows.get(selected);
      if (previous) {
        delete previous.row.dataset.current;
        previous.button.setAttribute("aria-expanded", "false");
      }
      selected = id;
      current.row.dataset.current = "";
      current.button.setAttribute("aria-expanded", "true");
      detailSlot.hidden = false;
      detailTitle.textContent = current.entry.title;
      detailDate.textContent = current.dates;
      detailCitation.textContent = current.entry.citation || "";
      detailCitation.hidden = !current.entry.citation;
      detailText.textContent = current.entry.description || "";
      detailText.hidden = !current.entry.description;
    }
    if (action === "focus" || action === "activate") {
      const message = [current.entry.title, current.dates, current.entry.citation, current.entry.description]
        .filter(Boolean).join(". ");
      if (announcement.textContent !== message) announcement.textContent = message;
    }
  }

  for (const [date, label, extra] of axis) {
    const tick = element("span", "career-tick");
    tick.style.setProperty("--position", `${position(date)}%`);
    if (extra) tick.dataset.extra = "";
    tick.append(element("span", "career-tick-label", label));
    ticks.append(tick);
  }

  function trackWithGrid() {
    const track = element("div", "career-track");
    for (const date of gridDates) {
      const gridline = element("div", "career-gridline");
      gridline.setAttribute("aria-hidden", "true");
      gridline.style.setProperty("--position", `${position(date)}%`);
      if (date === timelineEnd) gridline.dataset.edge = "";
      track.append(gridline);
    }
    return track;
  }

  function selectionControl(entry, row, dates, name, milestone = false) {
    const hitArea = element("div", milestone ? "career-milestone-hit" : "career-hit-area");
    const button = element("button", "career-control");
    button.type = "button";
    button.setAttribute("aria-expanded", "false");
    button.setAttribute("aria-controls", detail.id);
    button.setAttribute("aria-label", `${name}, ${dates}`);
    const hoverTarget = milestone ? row : hitArea;
    hoverTarget.addEventListener("pointerenter", event => {
      if (event.pointerType === "mouse") select(entry.id, "hover");
    });
    if (milestone) {
      button.addEventListener("focus", () => select(entry.id, "focus"));
    }
    row.addEventListener("click", event => {
      if (milestone) event.stopPropagation();
      select(entry.id, "activate");
    });
    hitArea.append(button);
    rows.set(entry.id, {entry, button, dates, row});
    return hitArea;
  }

  function milestoneMark(entry, belowBar) {
    const point = element("div", "career-milestone");
    point.style.setProperty("--position", `${position(entry.plotDate || entry.date)}%`);
    if (belowBar) point.dataset.below = "";
    if (entry.labelAfter) point.dataset.labelAfter = "";
    const diamond = element("span", "career-diamond");
    const label = element("span", "career-milestone-label text-small", entry.label);
    diamond.setAttribute("aria-hidden", "true");
    label.setAttribute("aria-hidden", "true");
    const control = selectionControl(entry, point, dateText(entry.date), `${entry.label}, ${entry.title}`, true);
    point.append(diamond, label, control);
    return point;
  }

  const entries = groups.flatMap(group => group.entries.map(entry => ({
    ...entry, category: group.label, color: group.color
  }))).sort((a, b) => a.start.localeCompare(b.start));

  for (const entry of entries) {
    const dates = `${dateText(entry.start)} – ${entry.end ? dateText(entry.end) : "Present"}`;
    const row = element("div", "career-row");
    const roleMilestones = milestones.filter(milestone => milestone.role === entry.id);
    if (roleMilestones.length) row.dataset.hasMilestones = "";
    row.style.setProperty("--series", entry.color);
    const label = element("div", "career-label");
    label.setAttribute("aria-hidden", "true");
    label.append(
      element("span", "career-label-name career-wide-label", entry.shortTitle || entry.title),
      element("span", "text-small text-muted career-wide-label", entry.shortOrganization || entry.organization),
      element("span", "career-label-name career-compact-label", entry.compact[0]),
      element("span", "text-small text-muted career-compact-label", entry.compact[1])
    );

    const track = trackWithGrid();
    const span = element("span", "career-span");
    span.setAttribute("aria-hidden", "true");
    const start = position(entry.start);
    span.style.setProperty("--start", `${start}%`);
    span.style.setProperty("--duration", `${position(entry.end || timelineEnd) - start}%`);
    span.addEventListener("click", event => {
      event.stopPropagation();
      select(entry.id, "activate");
    });
    track.append(span);
    for (const [index, milestone] of roleMilestones.entries()) {
      track.append(milestoneMark(milestone, index === 1));
    }

    const name = `${entry.title}, ${entry.organization}, ${entry.category}`;
    row.append(label, selectionControl(entry, row, dates, name), track);
    graph.append(row);
  }

  for (const group of groups) {
    const item = element("span", "career-legend-item");
    item.style.setProperty("--series", group.color);
    item.append(element("span", "career-legend-bar"), group.label);
    legend.append(item);
  }
  const milestoneKey = element("span", "career-legend-item");
  milestoneKey.append(element("span", "career-legend-diamond"), "Milestone");
  legend.append(milestoneKey);
})();
