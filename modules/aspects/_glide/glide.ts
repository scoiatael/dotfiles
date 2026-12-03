// Config reference: https://glide-browser.app/config

glide.prefs.set("sidebar.revamp", true);
glide.prefs.set("sidebar.verticalTabs", true);

glide.o.hint_size = "20px";
glide.keymaps.set("normal", "<D-S-c>", "url_yank");

const pinned_urls = [
  "https://app.gather.town/app/oiZp6OnQZKD7RX51/Wooting%20World",
  "https://app.v2.gather.town/app/wooting-officehev2-bfb336c4-e33b-4fc5-aeeb-f5bbc2e4f910",
  "https://www.notion.so/60eed1146a9c4240a7b0bd25d68fc240",
  "https://calendar.google.com/calendar/u/0/r",
  "https://dashboard.uptimerobot.com/",
  "https://cloud.digitalocean.com/apps",
  "https://temporal-ui.tail4b94e5.ts.net/namespaces/default/workflows",
  "https://core.jdslabs.com/",
  "https://flux-web.tail4b94e5.ts.net/",
  "https://login.tailscale.com/admin/machines",
  "https://preview-control.tail4b94e5.ts.net/",
  "https://mono.wooting.io/",
  "https://linear.app/wooting/reviews",
  "https://devdocs.io/",
  "https://admin.shopify.com/store/wooting-cn/orders",
  "https://www.figma.com/jam",
];

// Pinned tabs survive session restore, so match on hostname to avoid opening duplicates.
glide.autocmds.create("WindowLoaded", async () => {
  const open_tabs = await browser.tabs.query({ pinned: true, currentWindow: true });
  const open_hosts = new Set(open_tabs.map((tab) => tab.url && new URL(tab.url).hostname));
  for (const url of pinned_urls) {
    if (!open_hosts.has(new URL(url).hostname)) {
      await browser.tabs.create({ url, pinned: true, active: false });
    }
  }
});
