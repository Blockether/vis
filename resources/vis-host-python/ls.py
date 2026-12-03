# List directories through the host.


def __vis_install_ls__():
    from vis_results import page

    scope = globals()

    def ls(paths=None, *args, **kwargs):
        """List directories. is_ignored=False keeps ignored entries out."""
        reply = scope["__vis_ls_page__"](paths, args, kwargs)
        if isinstance(reply, list):
            return reply
        if not isinstance(reply, dict):
            raise RuntimeError(f"Invalid reply from the listing bridge: {reply!r}")
        return page(scope, reply)

    scope["ls"] = ls


__vis_install_ls__()
del __vis_install_ls__
