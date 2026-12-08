// Config reference: https://glide-browser.app/config

glide.prefs.set("sidebar.revamp", true);
glide.prefs.set("sidebar.verticalTabs", true);
glide.prefs.set("media.videocontrols.picture-in-picture.video-toggle-enabled", false);

glide.o.hint_size = "20px";
glide.keymaps.set("normal", "<D-S-c>", "url_yank");
glide.keymaps.set("normal", "<D-w>", "tab_close");
glide.keymaps.set("normal", "<D-z>", "tab_reopen");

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
  "https://app.notion.com",
];

glide.keymaps.set("normal", "<leader>o", async () => {
  glide.commandline.show({
    title: "pinned_urls",
    options: pinned_urls.map((url) => ({
      label: url,
      async execute() {
        const tab = await glide.tabs.get_first({
          url,
        });
        if (tab) {
          await browser.tabs.update(tab.id, {
            active: true,
            pinned: true,
          });
        } else {
          await browser.tabs.create({
            active: true,
            pinned: true,
            url,
          });
        }
      },
    })),
  });
}, { description: "Open the pinned URLs picker" });


glide.keymaps.set("normal", "<leader>b", async () => {
  const bookmarks = await browser.bookmarks.getRecent(1000);

  glide.commandline.show({
    title: "bookmarks",
    options: bookmarks.map((bookmark) => ({
      label: bookmark.title,
      async execute() {
        const tab = await glide.tabs.get_first({
          url: bookmark.url,
        });
        if (tab) {
          await browser.tabs.update(tab.id, {
            active: true,
          });
        } else {
          await browser.tabs.create({
            active: true,
            url: bookmark.url,
          });
        }
      },
    })),
  });
}, { description: "Open the recent bookmarks picker" });
