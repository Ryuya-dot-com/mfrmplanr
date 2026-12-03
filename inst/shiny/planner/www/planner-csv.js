// In Shinylive only a request from the running app can reach a Shiny download.
document.addEventListener("click", async event => {
  const button = event.target.closest("a.planner-csv");
  if (!button) return;
  event.preventDefault();
  if (!button.getAttribute("href") || button.classList.contains("disabled")) return;

  try {
    const request = new URL(button.href);
    if (button.dataset.rosterSelect) {
      const plan = document.getElementById(button.dataset.rosterSelect)?.value;
      if (!plan) throw new Error("No plan selected");
      request.searchParams.set("plan", plan);
    }
    const response = await fetch(request);
    if (response.status === 409) {
      window.alert("The selected plan is no longer available. Select a current plan to download its roster.");
      return;
    }
    const disposition = response.headers.get("Content-Disposition") || "";
    // Shiny quotes the ASCII filenames produced by these three CSV handlers.
    const filename = /filename="([^"]+\.csv)"/i.exec(disposition);
    if (!response.ok || !filename || !/^text\/csv\b/i.test(response.headers.get("Content-Type") || "")) {
      throw new Error("No CSV was returned");
    }
    const url = URL.createObjectURL(await response.blob());
    const link = document.createElement("a");
    link.href = url;
    link.download = filename[1];
    document.body.append(link);
    link.click();
    link.remove();
    // Give WebKit time to take ownership of the download before releasing it.
    setTimeout(() => URL.revokeObjectURL(url), 30000);
  } catch {
    window.alert("The CSV could not be downloaded. Please try again.");
  }
});
