-- Reference: https://www.superlogical.com/rex/docs/customize/config.md
-- Ported from config/wezterm/config.lua and smart-splits.lua.

rex.bind("cmd+[", "client.tab.previous")
rex.bind("cmd+]", "client.tab.next")
rex.bind("cmd+t", "client.tab.new")
rex.bind("cmd+w", "client.tab.close")
rex.bind("cmd+q", "pane.close")
rex.bind("cmd+shift+n", "client.window.new")

rex.bind("cmd+enter", "pane.copy_mode.enter")
rex.bind("ctrl+alt+u", "client.prompt.previous")
rex.bind("ctrl+alt+d", "client.prompt.next")

rex.bind("cmd+ctrl+shift+r", "client.config.reload")
rex.bind("cmd+ctrl+shift+=", "client.font.increase")
rex.bind("cmd+ctrl+-", "client.font.decrease")
rex.bind("cmd+ctrl+0", "client.font.reset")

for _, dir in ipairs({ "left", "right", "up", "down" }) do
	rex.bind("alt+" .. dir, "pane.focus", { direction = dir })
	rex.bind("ctrl+alt+" .. dir, "pane.resize", { direction = dir })
end
