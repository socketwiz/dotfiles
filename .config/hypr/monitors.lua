-- Scale, resolution and arrangement are set from the monitor panel in the top
-- bar, as are refresh rate and rotation, and saved for each monitor in
-- ~/.local/state/omarchy/monitors/settings. This file is for what the panel
-- doesn't cover, and it loads after Omarchy's defaults. A choice made in the
-- panel still wins for that monitor, unless the panel's choices are switched
-- off below.
--
-- See https://wiki.hypr.land/Configuring/Basics/Monitors/
-- List current monitors and supported resolutions with: hyprctl monitors all

-- Ignore the monitor panel's saved choices, so this file alone sets every
-- monitor, such as to keep the same setup in your dotfiles across machines.
-- The panel's changes then last only until Hyprland reloads. With the panel
-- off, match a monitor by its description rather than the port it's in:
-- hl.monitor({ output = "desc:Dell Inc. DELL U2723QE", mode = "preferred", position = "auto", scale = 1.5 })
-- omarchy_monitor_panel_settings = false

-- Scale every monitor without a choice of its own (Omarchy picks "auto").
-- hl.monitor({ output = "", mode = "preferred", position = "auto", scale = 1.6 })

-- GTK and XWayland scale, a whole number (Omarchy sets 2 until a scale is
-- chosen in the panel, then follows the lowest monitor scale).
-- hl.env("GDK_SCALE", "1")

-- Keep a monitor off, such as the phantom output an Apple 6K XDR can show.
-- hl.monitor({ output = "DP-3", disabled = true })

-- Run a mode the panel doesn't offer: a resolution below 1080p or of another
-- shape, a fast rate at a resolution other than the current one, or a scale
-- outside its presets.
-- hl.monitor({ output = "DP-2", mode = "2560x1440@144", position = "auto", scale = 1.5 })

-- 10-bit color.
-- hl.monitor({ output = "DP-2", mode = "preferred", position = "auto", scale = 1, bitdepth = 10 })

-- Variable refresh rate (0 = off, 1 = always, 2 = fullscreen only, 3 = fullscreen games/video).
-- hl.config({ misc = { vrr = 2 } })

-- Kept from your earlier monitors.lua, which is saved as monitors.lua.bak.1796644341.
-- These dotfiles run on both the laptop and the desktop, which want different
-- scaling, so pick at load time instead of hardcoding one machine's choice.
--
-- An eDP connector is an internal laptop panel. Only the laptop has one, so it
-- is a reliable way to tell the two apart without hardcoding a hostname.
local function has_internal_panel()
  local pipe = io.popen("ls -1 /sys/class/drm 2>/dev/null")
  if not pipe then
    return false
  end
  local found = false
  for name in pipe:lines() do
    if name:lower():match("edp") then
      found = true
      break
    end
  end
  pipe:close()
  return found
end

-- Steam is X11 only, so it always runs under XWayland and never sees the
-- Wayland fractional scale. Left alone it renders at 1x and comes out too small
-- on a scaled display, so tell it the scale explicitly.
if has_internal_panel() then
  -- Laptop: retina-class internal panel, 2x scaling throughout.
  local omarchy_gdk_scale = 2
  local omarchy_monitor_scale = "auto"

  hl.env("GDK_SCALE", tostring(omarchy_gdk_scale))
  hl.env("STEAM_FORCE_DESKTOPUI_SCALING", "2")
  hl.monitor({ output = "", mode = "preferred", position = "auto", scale = omarchy_monitor_scale })
else
  -- Desktop: 28" 4K BenQ RD280U. A 1.25 fractional scale relies on Wayland
  -- fractional-scale-v1 for GTK, so GDK_SCALE stays unset. Leaving it at 2
  -- while the monitor scales 1.6 makes GTK apps oversized and blurry.
  hl.env("STEAM_FORCE_DESKTOPUI_SCALING", "1.25")
  hl.monitor({ output = "", mode = "preferred", position = "auto", scale = 1.25 })
end

-- Portrait/rotated secondary monitor (transform: 1 = 90, 3 = 270).
