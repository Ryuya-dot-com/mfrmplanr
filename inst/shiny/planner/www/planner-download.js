// In Shinylive only a request from the running app can reach a Shiny download.
document.addEventListener("click", async event => {
  const button = event.target.closest("a[data-planner-download]");
  if (!button) return;
  event.preventDefault();
  if (!button.getAttribute("href") || button.classList.contains("disabled")) return;

  const format = button.dataset.plannerDownload;
  try {
    const request = new URL(button.href);
    if (button.dataset.rosterSelect) {
      const plan = document.getElementById(button.dataset.rosterSelect)?.value;
      if (!plan) throw new Error("No plan selected");
      request.searchParams.set("plan", plan);
    }
    const response = await fetch(request);
    if (response.status === 409) {
      window.alert("The assignment roster has changed. Review the current design and download again.");
      return;
    }
    const disposition = response.headers.get("Content-Disposition") || "";
    const filename = /filename="([^"]+)"/i.exec(disposition)?.[1];
    const types = { csv: "text/csv", png: "image/png", rds: "application/octet-stream", md: "text/markdown" };
    const mime = (response.headers.get("Content-Type") || "").split(";")[0].trim().toLowerCase();
    if (!response.ok || mime !== types[format] || !filename?.endsWith("." + format)) {
      throw new Error("Unexpected download response");
    }
    const url = URL.createObjectURL(await response.blob());
    const link = document.createElement("a");
    link.href = url;
    link.download = filename;
    document.body.append(link);
    link.click();
    link.remove();
    // Give WebKit time to take ownership of the download before releasing it.
    setTimeout(() => URL.revokeObjectURL(url), 30000);
  } catch {
    window.alert(`The ${format.toUpperCase()} could not be downloaded. Please try again.`);
  }
});

document.addEventListener("click", async event => {
  const btn = event.target.closest("button[data-copy-target]");
  if (!btn) return;
  const el = document.getElementById(btn.dataset.copyTarget);
  if (!el) return;
  const text = el.textContent || "";
  try {
    if (navigator.clipboard?.writeText) {
      await navigator.clipboard.writeText(text);
    } else {
      const ta = document.createElement("textarea");
      ta.value = text;
      ta.style.position = "fixed";
      ta.style.opacity = "0";
      document.body.append(ta);
      ta.select();
      document.execCommand("copy");
      ta.remove();
    }
    const orig = btn.dataset.origLabel || btn.textContent;
    btn.dataset.origLabel = orig;
    btn.textContent = "Copied!";
    setTimeout(() => { btn.textContent = orig; }, 1400);
  } catch {
    window.alert("Could not copy text to clipboard.");
  }
});
