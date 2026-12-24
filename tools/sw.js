// The application was at the root of the site until December 2026. Browsers that
// opened it there keep its service worker, which would go on showing the old
// page: this one replaces it, empties its store and removes itself.
self.addEventListener("install", () => self.skipWaiting());
self.addEventListener("activate", (e) => e.waitUntil((async () => {
  // Other pages of the same domain, and app/, keep what is theirs.
  const root = self.registration.scope;
  for (const k of await caches.keys()) {
    const store = await caches.open(k);
    for (const r of await store.keys()) if (r.url.startsWith(root) && !r.url.startsWith(root + "app/")) await store.delete(r);
  }
  await self.registration.unregister();
  for (const c of await self.clients.matchAll({ type: "window" })) c.navigate(c.url).catch(() => {});
})()));
