// What the pages do: the theme switch, copy buttons, tabs, the list of a
// docs page's sections, and the landing page's two-thread demo.  Without
// this script the pages read the same: tabs show every panel, and the demo
// is a still.

const reduced = matchMedia("(prefers-reduced-motion: reduce)");

// ---------------------------------------------------------------------------
// The theme switch: dark and light follow the system until it is used.
{
  const toggle = document.querySelector(".theme-toggle");
  if (toggle) {
    toggle.hidden = false;
    toggle.addEventListener("click", () => {
      const root = document.documentElement;
      const dark = root.dataset.theme
        ? root.dataset.theme === "dark"
        : matchMedia("(prefers-color-scheme: dark)").matches;
      root.dataset.theme = dark ? "light" : "dark";
      try {
        localStorage.setItem("theme", root.dataset.theme);
      } catch {}
    });
  }
}

// ---------------------------------------------------------------------------
// The docs' sidebar is open in the page; where it is a list above the page
// (a narrow one), it starts closed.
{
  const sidebar = document.querySelector(".sidebar-in");
  if (sidebar) {
    if (matchMedia("(max-width: 920px)").matches) sidebar.open = false;
    sidebar.classList.add("ready");
  }
}

// ---------------------------------------------------------------------------
// Copy buttons: a sample's text, without its prompts.
if (navigator.clipboard) {
  for (const figure of document.querySelectorAll("figure.code")) {
    const button = figure.querySelector(".copy");
    const pre = figure.querySelector("pre");
    if (!button || !pre) continue;
    button.hidden = false;
    let timer;
    button.addEventListener("click", async () => {
      try {
        await navigator.clipboard.writeText(pre.textContent.replace(/^\$ /gm, ""));
      } catch {
        return;
      }
      figure.classList.add("copied");
      button.setAttribute("aria-label", "Copied");
      clearTimeout(timer);
      timer = setTimeout(() => {
        figure.classList.remove("copied");
        button.setAttribute("aria-label", "Copy");
      }, 1400);
    });
  }
}

// ---------------------------------------------------------------------------
// Tabs.  The panels of a .tabs become tabs, with a marker that slides under
// the chosen one.  Tabs of the same group (data-tabs) switch together, and
// the choice is kept for the next page.
{
  const groups = new Map();

  const choose = (name, label, focus) => {
    for (const tabs of groups.get(name) || []) {
      const buttons = [...tabs.list.children].filter((el) => el.matches("button"));
      const chosen = buttons.find((btn) => btn.textContent === label);
      if (!chosen) continue;
      for (const btn of buttons) {
        const on = btn === chosen;
        btn.setAttribute("aria-selected", on);
        btn.tabIndex = on ? 0 : -1;
      }
      for (const panel of tabs.panels) panel.hidden = panel.dataset.tab !== label;
      tabs.list.style.setProperty("--x", chosen.offsetLeft + "px");
      tabs.list.style.setProperty("--w", chosen.offsetWidth + "px");
      if (focus === tabs.list) chosen.focus();
    }
    try {
      localStorage.setItem("tabs:" + name, label);
    } catch {}
  };

  for (const el of document.querySelectorAll(".tabs")) {
    const name = el.dataset.tabs;
    const panels = [...el.querySelectorAll(":scope > .tab-panel")];
    const list = document.createElement("div");
    list.className = "tab-list";
    list.setAttribute("role", "tablist");
    for (const panel of panels) {
      const btn = document.createElement("button");
      btn.type = "button";
      btn.setAttribute("role", "tab");
      btn.textContent = panel.dataset.tab;
      btn.addEventListener("click", () => choose(name, panel.dataset.tab));
      list.append(btn);
      panel.setAttribute("role", "tabpanel");
    }
    const marker = document.createElement("span");
    marker.className = "tab-marker";
    list.append(marker);
    list.addEventListener("keydown", (event) => {
      const step = { ArrowRight: 1, ArrowLeft: -1 }[event.key];
      if (!step) return;
      const labels = panels.map((panel) => panel.dataset.tab);
      const at = labels.indexOf(list.querySelector('[aria-selected="true"]').textContent);
      choose(name, labels[(at + step + labels.length) % labels.length], list);
      event.preventDefault();
    });
    el.prepend(list);
    el.classList.add("live");
    if (!groups.has(name)) groups.set(name, []);
    groups.get(name).push({ list, panels });
  }

  for (const [name, all] of groups) {
    let label;
    try {
      label = localStorage.getItem("tabs:" + name);
    } catch {}
    const labels = all[0].panels.map((panel) => panel.dataset.tab);
    choose(name, labels.includes(label) ? label : labels[0]);
  }

  // the marker's place depends on the fonts and the width
  const place = () => {
    for (const [name, all] of groups) {
      const chosen = all[0].list.querySelector('[aria-selected="true"]');
      if (chosen) choose(name, chosen.textContent);
    }
  };
  addEventListener("resize", place);
  if (document.fonts) document.fonts.ready.then(place);
}

// ---------------------------------------------------------------------------
// A docs page's sections: the one being read is marked.
{
  const links = [...document.querySelectorAll(".toc a")];
  if (links.length && "IntersectionObserver" in window) {
    const byId = new Map(links.map((link) => [decodeURIComponent(link.hash.slice(1)), link]));
    const headings = [...byId.keys()].map((id) => document.getElementById(id)).filter(Boolean);
    const mark = () => {
      let current = headings[0];
      for (const heading of headings) {
        if (heading.getBoundingClientRect().top <= 120) current = heading;
      }
      for (const link of links) link.classList.toggle("current", link === byId.get(current.id));
    };
    addEventListener("scroll", mark, { passive: true });
    mark();
  }
}

// ---------------------------------------------------------------------------
// The landing page's ground follows the pointer: the grid's lines light up
// round it (--mx, --my, in the backdrop's own pixels), and the logos and
// glows lean with where it is on the page (--px, --py, from -1 to 1).
{
  const backdrop = document.querySelector(".backdrop");
  if (backdrop && !reduced.matches) {
    const home = backdrop.parentElement;
    let frame = 0;
    let at;
    addEventListener("pointermove", (event) => {
      at = event;
      if (frame) return;
      frame = requestAnimationFrame(() => {
        frame = 0;
        const box = backdrop.getBoundingClientRect();
        backdrop.style.setProperty("--mx", at.clientX - box.left + "px");
        backdrop.style.setProperty("--my", at.clientY - box.top + "px");
        home.style.setProperty("--px", ((at.clientX / innerWidth) * 2 - 1).toFixed(3));
        home.style.setProperty("--py", ((at.clientY / innerHeight) * 2 - 1).toFixed(3));
        backdrop.classList.add("live");
      });
    });
  }
}

// ---------------------------------------------------------------------------
// The pipeline draws itself once, when it is first seen.
{
  const stations = document.querySelector(".stations");
  if (stations && "IntersectionObserver" in window && !reduced.matches) {
    stations.classList.add("waiting");
    new IntersectionObserver(
      (entries, observer) => {
        if (!entries.some((entry) => entry.isIntersecting)) return;
        stations.classList.replace("waiting", "drawn");
        observer.disconnect();
      },
      { threshold: 0.4 },
    ).observe(stations);
  }
}

// ---------------------------------------------------------------------------
// The demo: the template's counter, on both threads.  A press on the phone
// sends the action to the background thread (as JSON, as miso does), update
// runs there and changes the model, and the patch comes back to the phone.
{
  const duo = document.querySelector(".duo");
  if (duo) {
    const count = duo.querySelector(".app-count");
    const model = duo.querySelector(".model-value");
    const out = duo.querySelector(".track-out");
    const back = duo.querySelector(".track-back");
    const steps = { AddOne: 1, SubtractOne: -1 };
    // the actions as their ToJSON instance writes them
    const names = { AddOne: '"add"', SubtractOne: '"subtract"' };
    let value = 0;
    let queue = Promise.resolve();

    const wait = (ms) => new Promise((done) => setTimeout(done, ms));

    // a packet along a track: across on a wide page, down on a narrow one
    const send = async (track, label, reverse) => {
      const packet = track.querySelector(".packet");
      packet.textContent = label;
      if (reduced.matches) return;
      const upright = getComputedStyle(duo).flexDirection === "column";
      const length = upright
        ? track.offsetHeight - packet.offsetHeight
        : track.offsetWidth - packet.offsetWidth;
      const at = (d) => (upright ? `translateY(${d}px)` : `translateX(${d}px)`);
      const [from, to] = reverse ? [length, 0] : [0, length];
      track.classList.add("busy");
      await packet.animate(
        [
          { transform: at(from), opacity: 0 },
          { transform: at(from + (to - from) * 0.12), opacity: 1, offset: 0.12 },
          { transform: at(from + (to - from) * 0.88), opacity: 1, offset: 0.88 },
          { transform: at(to), opacity: 0 },
        ],
        { duration: 620, easing: "cubic-bezier(0.5, 0, 0.2, 1)" },
      ).finished;
      track.classList.remove("busy");
    };

    const flash = (el, cls, ms) => {
      el.classList.add(cls);
      return wait(reduced.matches ? 0 : ms).then(() => el.classList.remove(cls));
    };

    const act = async (action) => {
      const button = duo.querySelector(`[data-action="${action}"]`);
      flash(button, "pressed", 180);
      await send(out, names[action], false);
      value += steps[action];
      model.textContent = value;
      flash(model, "changed", 420);
      await flash(duo.querySelector(`[data-line="${action}"]`), "running", 380);
      await send(back, `SetTextContent "${value}"`, true);
      count.textContent = value;
      flash(count, "changed", 420);
    };

    for (const button of duo.querySelectorAll(".app-button")) {
      button.addEventListener("click", () => {
        duo.classList.add("used");
        queue = queue.then(() => act(button.dataset.action));
      });
    }

    // once, when the page opens, to show that it moves
    if (!reduced.matches) {
      queue = queue.then(() => wait(900)).then(() => (duo.classList.contains("used") ? null : act("AddOne")));
    }
  }
}
