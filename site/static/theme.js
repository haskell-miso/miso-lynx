// The theme someone chose with the top bar's switch, set before the page is
// drawn (and that scripts run, for style.css).  Without a choice, dark and light follow the system (style.css).
document.documentElement.classList.add("js");
try {
  const theme = localStorage.getItem("theme");
  if (theme === "dark" || theme === "light") document.documentElement.dataset.theme = theme;
} catch {}
