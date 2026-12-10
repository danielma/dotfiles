# TODO

## Warn before closing a space with unfinished todos

When a space closes, its `todos/<spaceId>.md` may still have unchecked
`- [ ]` items. Closing should warn about them first, listing what's left.

**Blocked on Herdr.** There's no hook for this yet:

- `space.close`, and `tab.close` on a space's last tab, open Herdr's shipped
  `confirm` mod with a fixed title and detail. Shipped mods are restored on
  every start, so editing `confirm` doesn't stick.
- The only workaround is cloning `spaces` and `menu` and pointing the `dma`
  layout at the clones. That only covers the sidebar's right-click → Close.
  cmd-w and the palette still skip the check, and the clones stop getting
  Herdr updates.

Asked Herdr (via `herdr-app feedback`, 2026-11-17) for either:

1. The built-in close-space confirm lists unchecked items from
   `todos/<spaceId>.md`, or
2. A before-close hook or setting that lets a personal mod replace the
   confirm dialog for `space.close`.

When one of those ships, build the warning on it.
