# fortphoto delivery plan

fortphoto's features are in [README.md](README.md). The next goals make it a
finished application in both looks and a kind that FortShell can open.

## P1: icons and commands

Depends on FortUI U1 and U2.

- [ ] Every action a FortUI command with an icon, shown as a toolbar and menu
      bar in classic and as a command bar in Fluent, instead of text buttons.
      Delivered: the editor's menu bar (File, Edit, Image, View with icons
      and shortcuts), its toolbar and tool column, and the browser's toolbar,
      with Chicago95 or Fluent UI System Icons where installed. The side
      panel's actions (Apply, Reset, Crop) stay buttons with labels. Open:
      Chris's review of the gallery.

Acceptance: the gallery of fortphoto's windows in classic, fluent and
fluent-dark, reviewed by Chris.

## P2: photo kind and application shell

Depends on forthost H1 and FortUI U4 and U5.

- [ ] The photo with its edit list as a forthost kind, so FortShell opens
      photos too.
- [ ] Launching, Open With, the desktop entry and the macOS application on
      FortUI's application shell instead of fortphoto's own.
- [ ] Print preview on FortUI's `page_view`.

Acceptance: a photo opened from the file manager joins the running instance,
and the same photo opens in FortShell with its edit list.
