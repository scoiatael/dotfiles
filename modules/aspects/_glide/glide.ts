// Config reference: https://glide-browser.app/config

glide.prefs.set("sidebar.revamp", true);
glide.prefs.set("sidebar.verticalTabs", true);
glide.prefs.set("media.videocontrols.picture-in-picture.video-toggle-enabled", false);

glide.o.hint_size = "20px";
glide.keymaps.set("normal", "<D-S-c>", "url_yank");
glide.keymaps.set("normal", "<D-w>", "tab_close");
glide.keymaps.set("normal", "<D-z>", "tab_reopen");

declare const pinnedUrls: Record<string, string>; // injected by nix from `config.glide.pinnedUrls`

glide.keymaps.set("normal", "<leader>o", async () => {
  glide.commandline.show({
    title: "pinned_urls",
    options: Object.entries(pinnedUrls).map(([label, url]) => ({
      label: `${label}: ${url}`,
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
