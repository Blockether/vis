"""A loose extension with local view callbacks and a blocking form."""

from blockether import vis

ext = vis.Extension("relay-demo", description="Check view relays.", version="1.0.0")
_seen: list[str] = []


class Relay:
    @ext.method(tag="mutation")
    def open(self) -> str:
        """Open a view that records button presses."""
        app = vis.ui.app("Relay", vis.ui.button("go", "Go"), key="relay")
        return vis.View.attach(app, on_event=lambda event: _seen.append(event.node_id)).view_id

    @ext.method(tag="observation")
    def last_event(self) -> str:
        """Return the last button press."""
        return _seen[-1] if _seen else ""

    @ext.method(tag="mutation")
    def ask(self) -> str:
        """Ask for a name and validate it in this call."""

        def check(value, values):
            if value != values["full_name"] or value != "Ada":
                return "Use Ada."
            return None

        field = vis.ui.plaintext("full_name", label="Name", validate=check)
        answer = vis.hitl.ask("Name", vis.ui.section("name_fields", field))
        return answer.get("full_name", "")


ext.expose(Relay(), name="relay")
