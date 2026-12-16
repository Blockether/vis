from blockether.vis import Extension, View, slash, ui

ext = Extension()
view = None
calls = 0


@ext.app_action("clicked")
def clicked(event):
    view.node("result").set(f"Delivered {calls}")
    view.flush()


@ext.app(key="slash-test")
def open_app(app):
    global view
    view = View.attach(
        ui.app("Slash test", ui.button("go", "Go"),
               ui.paragraph("result", "Waiting"), key="slash-test"),
        on_event=clicked,
        on_reload=open_app,
    )


@ext.slash("slash-test")
def run(payload):
    global calls
    assert payload["session_id"] and payload["session_root"]
    if payload["args"] == ["check"]:
        assert payload["raw"] == "/slash-test check"
        return slash.ok("Static check", body="Done")
    if payload["args"] == ["fail"]:
        raise ValueError("Fixture callback failed")
    calls += 1
    open_app(None)
    return slash.ok(f"Opened {calls}")
