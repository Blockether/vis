"""Process-start TLS compatibility policy for the Python worker.

VIS_PYTHON_TLS_STRICT defaults to true. False removes only VERIFY_X509_STRICT
from assignments to ssl.SSLContext.verify_flags, including stdlib and library
factories. Certificate trust, hostname checking and every other flag are unchanged.
This is not a security boundary: callers still own their SSL contexts. Libraries
using another TLS implementation and external processes are unaffected.

The session worker calls configure() before guest code makes contexts.
"""

from __future__ import annotations

import os

TYPE_CHECKING = False
if TYPE_CHECKING:
    import ssl

#: The stdlib property, kept from the first change. None: `ssl` has its own.
_strict_flags: property | None = None


def _lenient_flags(context: ssl.SSLContext, value: int) -> None:
    import ssl

    # configure() keeps the property before it installs this setter.
    _strict_flags.fset(  # pyright: ignore[reportOptionalMemberAccess, reportOptionalCall]
        context, value & ~int(ssl.VERIFY_X509_STRICT)
    )


def configure(strict: bool) -> None:
    """Apply the policy: True restores stdlib flags, False clears only STRICT.

    Existing contexts keep their flags. Contexts that receive flags later use the policy.
    """
    if not isinstance(strict, bool):
        raise TypeError("strict must be a bool")
    global _strict_flags
    if strict and _strict_flags is None:
        # The default must not import ssl: a session without TLS does not need it.
        return
    import ssl

    if _strict_flags is None:
        # The class has a property. typeshed shows the value of an instance.
        _strict_flags = ssl.SSLContext.verify_flags  # pyright: ignore[reportAssignmentType]
    flags = _strict_flags
    if not strict:
        flags = flags.setter(_lenient_flags)  # pyright: ignore[reportOptionalMemberAccess]
    ssl.SSLContext.verify_flags = flags  # pyright: ignore[reportAttributeAccessIssue]


def _configure() -> None:
    strict = os.environ.get("VIS_PYTHON_TLS_STRICT", "true")
    if strict not in ("true", "false"):
        raise ValueError("VIS_PYTHON_TLS_STRICT must be true or false")
    if strict == "false":
        configure(False)


_configure()
