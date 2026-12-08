# Starting work: machine, project, draft

Review session controls with `npm run storybook` and the full flow with `npm run dev`.

## Machine, project and session actions

Use the machine or project the row already identifies.

| Row | Owns | Actions |
| --- | --- | --- |
| Machine (gateway) | its projects | new session · new session in a draft · **Switch project** · machine settings |
| Project (folder) | its sessions | Delete project sessions from `⋯` |
| Session | itself | Open, rename, delete |

## Decisions

| Control | Behavior |
| --- | --- |
| Machine menu | One `⋯` in the header holds all machine actions. |
| `New session` | Use the current project. Show a hint such as `in vis · ~/vis · last used 7m ago`. |
| `New session in a draft…` | Show it in the same menu when `Offer drafts` is on. The setting applies to every machine on the device. When off, skip the project-or-copy prompt. The gateway checks draft support. |
| `Switch project` | Use a bottom sheet on phones and an anchored sheet on desktop. Save two-button dialogs for confirmation. |
| Folder browser | Use breadcrumbs. Open folders, select ancestors, go above home to `/`, or create and select a folder. Mark known projects. The gateway checks whether the selected folder is a Git repo. |
| Pencil | Toggle breadcrumbs and an editable path. Typing filters folders. In path mode, keep the icon selected, with a full touch target and invisible border. |

Review phone and desktop layouts in light and dark themes, including a state that could break the design.

- Use production `Button`, `MachineTab` and `PencilIcon`. Phone menus use bottom sheets with a scrim. Use sentence case and emphasize only the primary action.
- Import the machine, project and session components. Keep row heights, column alignment and counts on one line. Define shared class strings once and reuse input, badge, row and settings-panel styles.

## Required states

- **One machine.** Skip the machine picker and headers. Move `⋯` to the top bar.
- **Unreachable machine.** Mark it unavailable and disable actions that need a connection.
- **Deep path.** Support `/`, 90 home entries and paths wider than 390px. Cut breadcrumbs from the left and keep the current folder visible.
