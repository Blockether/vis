"""Display text supplied with a host result. The mapping stays unchanged."""


def _repr(result):
    text = result.__dict__.get("_vis_display")
    return dict.__repr__(result) if text is None else text


def _with_display(result, text):
    if isinstance(result, dict) and hasattr(result, "__dict__"):
        result._vis_display = text
    return result


def page(namespace, reply):
    """Decode the host's listing or file page."""
    if "error" in reply:
        raise ValueError(reply["error"]["message"])
    return namespace["__vis_as_result__"](reply)


def install(namespace):
    """Install the display decoder on the session's result types."""
    namespace["__VisResult__"].__repr__ = _repr
    original_as_result = namespace["__vis_as_result__"]

    def as_result(value, paging=None):
        if isinstance(value, dict) and "__vis_display__" in value and "value" in value:
            return _with_display(
                original_as_result(value["value"], paging), value["__vis_display__"]
            )
        return original_as_result(value, paging)

    namespace["__vis_with_display__"] = _with_display
    namespace["__vis_as_result__"] = as_result
