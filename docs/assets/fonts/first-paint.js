// Use one set of font metrics for the lifetime of the page. Late downloads
// stay in the browser cache for the next navigation.
{
  const families = {
    Inter: ["--font-body", "system-ui, sans-serif"],
    "Bricolage Grotesque": ["--font-heading", "var(--font-body)"],
    "IBM Plex Mono": ["--font-code", "monospace"],
  };
  const faces = [...document.fonts].filter(face => Object.hasOwn(families, face.family));
  for (const face of faces) face.load().catch(() => {});

  requestAnimationFrame(() => {
    for (const face of faces) {
      if (face.status !== "loaded") {
        document.documentElement.style.setProperty(...families[face.family]);
      }
    }
  });
}
