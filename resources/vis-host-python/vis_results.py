"""Model-facing views of Vis results. Mappings and JSON keep every original field.

The runtime still owns result identity, shell handles and execution. Page requests
come from the host. Installation changes the session-local result classes, never
builtins.dict or a process-global runtime class. Unknown operations keep dict repr
at the top level. Use the variable holding a result to inspect keys, or pass it
to dict()/json.dumps().
"""

from copy import deepcopy
from reprlib import recursive_repr


@recursive_repr(fillvalue="{...}")
def _mapping_repr(result):
    return repr({key: value for key, value in result.items() if value is not None})


def _host_repr(result):
    cached = result.__dict__.get("_vis_display")
    if isinstance(cached, str):
        return cached
    if cached is not None:
        text, original = cached
        try:
            if dict.__eq__(result, original):
                return text
        except RecursionError:
            pass
        return dict.__repr__(result)
    return None


def _host_result_repr(result):
    shown = _host_repr(result)
    if shown is not None:
        return shown
    if result.get("op") == "get_session":
        return _mapping_repr(result)
    return dict.__repr__(result)


def _with_display(result, text):
    if (
        isinstance(result, dict)
        and isinstance(text, str)
        and hasattr(result, "__dict__")
    ):
        result._vis_display = (text, deepcopy(dict(result)))
    return result


_DEFAULT = object()


def _next_page(namespace, result):
    row = result._vis_page
    request = row["next"]
    if request is None:
        raise StopIteration
    return page(namespace, _page_call(namespace, request))


def _all_pages(namespace, result, max_pages):
    row = result._vis_page
    request = row["all"]
    if max_pages is not _DEFAULT:
        # Unserializable values must reach the same host count check as other
        # invalid counts. False is an invalid count and fits on the wire.
        count = max_pages if isinstance(max_pages, int) or max_pages is None else False
        request = {**request, "max_pages": count}
    return namespace["__VisResultStr__"](_page_call(namespace, request))


def _page_call(namespace, request):
    reply = namespace["__vis_page_call__"](request)
    if isinstance(reply, dict) and "__vis_file_error__" in reply:
        error = reply["__vis_file_error__"]
        if error["kind"] == "ValueError":
            raise ValueError(error["message"])
        raise RuntimeError(error["message"])
    return reply


def _text_snapshot(result):
    return str, (str(result),)


def page(namespace, reply):
    """Bind an opaque host continuation to the existing public result type."""
    if "error" in reply:
        raise ValueError(reply["error"]["message"])
    row = reply["__vis_page__"]
    if row["data"].get("op") == "_bash_logs":
        result = _with_display(
            namespace["__vis_typed_result__"](row["data"]), row.get("display")
        )
    else:
        result = namespace["__vis_text_page__"](row["text"])
        result.next_offset = row["next_offset"]
        result.is_capped = row["next"] is not None
    result._vis_page = row
    return result


def install(namespace):
    """Install presentation and the host page transport on session result types."""
    namespace["__VisDict__"].__repr__ = _mapping_repr
    namespace["__VisResult__"].__repr__ = _host_result_repr
    shell = namespace["__VisShell__"]
    shell.__repr__ = _host_result_repr
    if "__vis_page_call__" not in namespace:
        return

    class _TextPage(namespace["__VisTextPage__"]):
        def __next__(self):
            return _next_page(namespace, self)

        def all(self, max_pages=_DEFAULT):
            """Read a window in one host call. None reads to the end."""
            return _all_pages(namespace, self, max_pages)

        __reduce__ = _text_snapshot

    namespace["__vis_text_page__"] = _TextPage
    original_as_result = namespace["__vis_as_result__"]
    original_shell_next = shell.__next__
    original_log_page = shell.__vis_log_page__
    original_log_spec = shell.__vis_log_spec__

    def as_result(value, paging=None):
        if isinstance(value, dict):
            if "__vis_page__" in value:
                return page(namespace, value)
            if "__vis_display__" in value and "value" in value:
                return _with_display(
                    original_as_result(value["value"], paging), value["__vis_display__"]
                )
        return original_as_result(value, paging)

    def shell_next(result):
        if "_vis_page" in result.__dict__:
            return _next_page(namespace, result)
        return original_shell_next(result)

    def log_page(result, args):
        value = original_log_page(result, args)
        if isinstance(value, dict) and "__vis_page__" in value:
            return page(namespace, value)
        return value

    def log_spec(result):
        if "_vis_page" in result.__dict__:
            return True  # The host, not the result map, keeps the actual request.
        return original_log_spec(result)

    def shell_all(result, max_pages=_DEFAULT):
        log_spec(result)  # Keep the error that asks the reader to start on a page.
        return _all_pages(namespace, result, max_pages)

    namespace["__vis_with_display__"] = _with_display
    namespace["__vis_as_result__"] = as_result
    shell.__next__ = shell_next
    shell.__vis_log_page__ = log_page
    shell.__vis_log_spec__ = log_spec
    shell.all = shell_all
