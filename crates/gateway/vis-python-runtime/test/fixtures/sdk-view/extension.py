from blockether import vis

ext = vis.Extension()


def check_note(value, values):
    if value != values["confirm"]:
        return "The notes must match."
    return None


@ext.app_action("review_action")
def review_action(event: vis.ui.ViewEvent):
    if event.type == "submit":
        vis.state.set("last", event.values["note"])
        panel.set_status(event.submission_id, "answered")


@ext.app(key="review")
def open_review(app):
    global panel
    panel = vis.View.attach(
        vis.ui.app(
            "Review",
            vis.ui.plaintext("note", label="Note", validate=check_note),
            vis.ui.plaintext("confirm", label="Repeat the note"),
            vis.ui.button("send", label="Send", action="submit"),
            key=app["key"],
        ),
        on_event=review_action,
        on_reload=open_review,
    )


@ext.tool()
async def status():
    return {"last": vis.state.get("last"), "view_id": panel.id}
