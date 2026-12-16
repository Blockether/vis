import pytest
from blockether.vis import Extension


def open_board(app):
    return None


def test_extension_carries_the_function_of_a_session_app_by_name():
    ext = Extension("board", description="Board fixture.")
    ext.app(
        placement="session",
        key="board",
        title="Board",
        icon="review",
        surfaces={"session": "sidebar"},
    )(open_board)
    spec = ext._compile()._spec()
    # The host finds the function by this name in the code of a new process.
    assert spec["session_app"] == {
        "marker": "session_app",
        "key": "board",
        "title": "Board",
        "open": f"{__name__}:open_board",
        "icon": "review",
        "surfaces": {"session": "sidebar"},
    }


def test_session_app_names_the_agent_roles_of_its_sessions():
    ext = Extension("board", description="Board fixture.")
    ext.app(
        placement="session", key="board", title="Board", roles=["leader", "leader"]
    )(open_board)
    assert ext._compile()._spec()["session_app"]["roles"] == ["leader"]


def test_session_app_refuses_a_function_that_a_new_process_cannot_find():
    with pytest.raises(TypeError, match="module level"):
        ext = Extension("board", description="Board fixture.")
        ext.app(placement="session", key="board", title="Board")(lambda app: None)
        ext._compile()._spec()


@pytest.mark.parametrize(
    ("kwargs", "error"),
    [
        ({"key": " "}, ValueError),
        ({"title": ""}, ValueError),
        ({"icon": "typo"}, ValueError),
        ({"surfaces": {"session": "typo"}}, TypeError),
        ({"roles": ()}, ValueError),
        ({"roles": ("boss",)}, ValueError),
    ],
)
def test_session_app_refuses_a_wrong_field(kwargs, error):
    ext = Extension("board", description="Board fixture.")
    fields = {"key": "board", "title": "Board", **kwargs}
    with pytest.raises(error):
        ext.app(placement="session", **fields)(open_board)
        ext._compile()._spec()
