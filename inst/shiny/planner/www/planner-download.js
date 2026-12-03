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
    const types = { csv: "text/csv", png: "image/png", rds: "application/octet-stream" };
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
