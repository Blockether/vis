"""Generated wire types. Do not edit.

These types come from the schemas in `vis-contract/schema/`.
Run `python tests/test_contracts.py` in `sdk/` to
write this file again.
"""

from __future__ import annotations

from typing import (
    TYPE_CHECKING,
    Generic,
    Literal,
    NotRequired,
    TypeAlias,
    TypedDict,
    TypeVar,
)

from blockether.vis._wire import JSONValue as JSONValue

ViewInputReason: TypeAlias = Literal["submitted", "cancelled", "interrupted", "timeout"]


CommonNonBlankString: TypeAlias = str


ViewInputValue: TypeAlias = None | str | bool | float | list[str]


class ViewAnswer(TypedDict):
    is_submitted: bool
    reason: ViewInputReason
    request_id: CommonNonBlankString
    values: NotRequired[dict[str, ViewInputValue]]


class SdkInputWait(TypedDict):
    answer: ViewAnswer | None


class EmptyObject(TypedDict):
    """An empty acknowledgement."""


ViewDiffSide: TypeAlias = Literal["old", "new"]


class ViewAnchor(TypedDict):
    """The diff lines that a thread belongs to: the file path, the old or new side and
    the 1-based line on that side. For a range of lines, start_line is the first
    line and line is the last line. start_side is the side of the first line when it
    is not side. The thread shows below the last line.
    """

    path: CommonNonBlankString
    side: ViewDiffSide
    start_side: NotRequired[ViewDiffSide]
    start_line: NotRequired[int]
    line: int


class ViewSubmissionComment(TypedDict):
    node_id: CommonNonBlankString
    thread_id: CommonNonBlankString
    message_id: CommonNonBlankString
    anchor: NotRequired[ViewAnchor]
    item_id: NotRequired[CommonNonBlankString]
    body: str


class ViewEachCopy(TypedDict):
    """The copy of an `each` template that the person pressed. `node_id` is then the
    template id.
    """

    each_id: CommonNonBlankString
    key: str


class SdkViewEvent(TypedDict):
    type: Literal[
        "activate",
        "change",
        "draft",
        "reorder",
        "select",
        "shortcut",
        "submit",
        "validate",
    ]
    seq: int
    at: int
    node_id: NotRequired[str]
    item_id: NotRequired[str]
    thread_id: NotRequired[str]
    submission_id: NotRequired[str]
    action: NotRequired[str]
    key: NotRequired[str]
    is_set: NotRequired[bool]
    item_ids: NotRequired[list[str]]
    value: NotRequired[ViewInputValue]
    values: NotRequired[dict[str, ViewInputValue]]
    comments: NotRequired[list[ViewSubmissionComment]]
    request_id: NotRequired[str]
    is_removed: NotRequired[bool]
    copy: NotRequired[ViewEachCopy]
    before_id: NotRequired[str | None]


ViewSettlementReason: TypeAlias = Literal[
    "completed",
    "failed",
    "cancelled",
    "interrupted",
    "superseded",
    "timeout",
    "undeliverable",
]


ViewViewState: TypeAlias = dict[str, JSONValue]


ViewIsGrowing: TypeAlias = bool


ViewExpr: TypeAlias = JSONValue


ViewBind: TypeAlias = dict[str, ViewExpr]


ViewHint: TypeAlias = str


ViewTone: TypeAlias = Literal["error", "idle", "ok", "running", "warn"]


class ViewComponentVariant1(TypedDict):
    id: CommonNonBlankString
    label: NotRequired[CommonNonBlankString]
    type: Literal["status"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    text: CommonNonBlankString
    tone: ViewTone
    detail: NotRequired[CommonNonBlankString]


class ViewComponentVariant2(TypedDict):
    id: CommonNonBlankString
    label: NotRequired[CommonNonBlankString]
    type: Literal["progress"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    value: NotRequired[None | float]
    done: NotRequired[int]
    total: NotRequired[int]


class ViewStep(TypedDict):
    id: CommonNonBlankString
    label: CommonNonBlankString
    tone: ViewTone
    detail: NotRequired[CommonNonBlankString]
    value: NotRequired[None | float]


class ViewComponentVariant3(TypedDict):
    id: CommonNonBlankString
    label: NotRequired[CommonNonBlankString]
    type: Literal["steps"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    steps: list[ViewStep]


class ViewLane(TypedDict):
    """One bar of a timeline. Times are epoch milliseconds. A lane without end still
    runs, and end is never before start.
    """

    id: CommonNonBlankString
    label: CommonNonBlankString
    tone: ViewTone
    detail: NotRequired[CommonNonBlankString]
    start: int
    end: NotRequired[int]


class ViewComponentVariant4(TypedDict):
    id: CommonNonBlankString
    label: NotRequired[CommonNonBlankString]
    type: Literal["timeline"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    lanes: list[ViewLane]


class ViewBadgeItem(TypedDict):
    """One badge: a short label with an optional tone."""

    id: CommonNonBlankString
    label: CommonNonBlankString
    tone: NotRequired[ViewTone]


class ViewComponentVariant5(TypedDict):
    id: CommonNonBlankString
    label: NotRequired[CommonNonBlankString]
    type: Literal["badge"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    badges: list[ViewBadgeItem]


class ViewListItem(TypedDict):
    """One item of a list: its text, with an optional second line and tone."""

    id: CommonNonBlankString
    text: CommonNonBlankString
    detail: NotRequired[CommonNonBlankString]
    tone: NotRequired[ViewTone]


class ViewComponentVariant6(TypedDict):
    id: CommonNonBlankString
    label: NotRequired[CommonNonBlankString]
    type: Literal["list"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    is_ordered: bool
    items: list[ViewListItem]


ViewChartKind: TypeAlias = Literal["bar", "line"]


class ViewChartSeries(TypedDict):
    """One series of a chart. Value N belongs to category N. A series can be shorter
    than the categories.
    """

    id: CommonNonBlankString
    label: CommonNonBlankString
    tone: NotRequired[ViewTone]
    values: list[float]


class ViewComponentVariant7(TypedDict):
    id: CommonNonBlankString
    label: NotRequired[CommonNonBlankString]
    type: Literal["chart"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    kind: ViewChartKind
    categories: NotRequired[list[CommonNonBlankString]]
    series: list[ViewChartSeries]


class ViewComponentVariant8(TypedDict):
    id: CommonNonBlankString
    label: NotRequired[CommonNonBlankString]
    type: Literal["log"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    lines: list[str]
    line_tones: NotRequired[
        list[Literal["idle", "running", "ok", "warn", "error"] | None]
    ]
    window_lines: int
    total_lines: NotRequired[int]
    default_expanded: NotRequired[bool]


ViewAlignment: TypeAlias = Literal["left", "right"]


class ViewTableColumn(TypedDict):
    id: CommonNonBlankString
    label: CommonNonBlankString
    align: NotRequired[ViewAlignment]
    is_numeric: NotRequired[bool]


class ViewRow(TypedDict):
    id: CommonNonBlankString
    cells: list[str]
    tone: NotRequired[ViewTone]
    parent: NotRequired[CommonNonBlankString]
    numbers: NotRequired[list[float | None]]


class ViewTableGroup(TypedDict):
    id: CommonNonBlankString
    label: NotRequired[CommonNonBlankString]
    tone: NotRequired[ViewTone]
    order: NotRequired[int]
    is_open: NotRequired[bool]


ViewTableOrder: TypeAlias = Literal["insertion", "newest-first"]


ViewSortDirection: TypeAlias = Literal["asc", "desc"]


class ViewComponentVariant9Order2(TypedDict):
    by: CommonNonBlankString
    dir: NotRequired[ViewSortDirection]


class ViewComponentVariant9(TypedDict):
    id: CommonNonBlankString
    label: NotRequired[CommonNonBlankString]
    type: Literal["table"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    columns: list[ViewTableColumn]
    rows: list[ViewRow]
    groups: NotRequired[list[ViewTableGroup]]
    max_rows: int
    order: ViewTableOrder | ViewComponentVariant9Order2
    is_selectable: NotRequired[bool]
    selected_ids: NotRequired[list[CommonNonBlankString]]
    is_sortable: NotRequired[bool]
    is_reorderable: NotRequired[bool]


ViewLinkTarget: TypeAlias = Literal["attachment", "path", "url"]


class ViewLink(TypedDict):
    id: CommonNonBlankString
    label: CommonNonBlankString
    target_kind: ViewLinkTarget
    target: CommonNonBlankString
    tone: NotRequired[ViewTone]


class ViewComponentVariant10(TypedDict):
    id: CommonNonBlankString
    label: NotRequired[CommonNonBlankString]
    type: Literal["link"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    links: list[ViewLink]


ViewReveals: TypeAlias = CommonNonBlankString


class ViewComponentVariant11(TypedDict):
    id: CommonNonBlankString
    type: Literal["card"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    label: NotRequired[CommonNonBlankString]
    title: CommonNonBlankString
    text: NotRequired[str]
    tone: NotRequired[ViewTone]
    meta: NotRequired[CommonNonBlankString]
    is_selectable: NotRequired[bool]
    reveals: NotRequired[ViewReveals]
    clicks: NotRequired[int]


ViewFlexDirection: TypeAlias = Literal["row", "column"]


ViewGap: TypeAlias = Literal["none", "xs", "sm", "md", "lg"]


ViewFlexAlign: TypeAlias = Literal["start", "center", "end", "stretch", "baseline"]


ViewFlexJustify: TypeAlias = Literal["start", "center", "end", "between"]


class ViewComponentVariant12(TypedDict):
    """Lays its children out on one line, like a CSS flex box. A surface rounds `gap`
    to whole cells in a terminal.
    """

    id: CommonNonBlankString
    type: Literal["flex"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    direction: ViewFlexDirection
    is_wrapping: NotRequired[bool]
    gap: NotRequired[ViewGap]
    align: NotRequired[ViewFlexAlign]
    justify: NotRequired[ViewFlexJustify]
    children: list[ViewComponent]


ViewSize: TypeAlias = Literal["xs", "sm", "md", "lg"]


class ViewComponentVariant13(TypedDict):
    """Lays its children out in equal columns that continue in aligned rows. A surface
    shows as many columns of at least `min_width`, with `gap` between them, as fit,
    and at most `columns`. The narrowest surface shows one column.
    """

    id: CommonNonBlankString
    type: Literal["grid"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    columns: NotRequired[int]
    min_width: NotRequired[ViewSize]
    gap: NotRequired[ViewGap]
    children: list[ViewComponent]


ViewCommandIcon: TypeAlias = Literal[
    "refresh",
    "more",
    "plus",
    "search",
    "filter",
    "list",
    "grid",
    "columns",
    "rows",
    "wrap",
    "expand",
    "collapse",
    "copy",
    "edit",
    "trash",
    "sort",
    "settings",
]


class ViewComponentVariant14(TypedDict):
    """A framed part of the view, like a card. Its head shows the label, the icon and
    the description.
    """

    id: CommonNonBlankString
    type: Literal["section"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    label: NotRequired[CommonNonBlankString]
    description: NotRequired[CommonNonBlankString]
    icon: NotRequired[ViewCommandIcon]
    children: list[ViewComponent]


class ViewComponentVariant15(TypedDict):
    """A part of the view that a person opens and closes with its label. Local choices
    stay through updates.
    """

    id: CommonNonBlankString
    type: Literal["collapsible"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    label: CommonNonBlankString
    description: NotRequired[CommonNonBlankString]
    icon: NotRequired[ViewCommandIcon]
    default_expanded: NotRequired[bool]
    children: list[ViewComponent]


class ViewComponentVariant16(TypedDict):
    """A window over the view, with its label as the title. It shows only while
    `is_open` is true. A person closes it with `activate` on the dialog: the host
    sets `is_open` to false and then sends the owner the `activate` event.
    """

    id: CommonNonBlankString
    type: Literal["dialog"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    side: NotRequired[Literal["center", "left", "right", "bottom"]]
    label: CommonNonBlankString
    description: NotRequired[CommonNonBlankString]
    is_open: bool
    children: list[ViewComponent]


ViewActionVariant1 = TypedDict(
    "ViewActionVariant1",
    {
        "$set": "list[JSONValue]",
    },
)


ViewStatePath: TypeAlias = str


ViewActionVariant2 = TypedDict(
    "ViewActionVariant2",
    {
        "$toggle": "ViewStatePath",
    },
)


ViewActionVariant3 = TypedDict(
    "ViewActionVariant3",
    {
        "$sort": "list[JSONValue]",
    },
)


ViewAction: TypeAlias = ViewActionVariant1 | ViewActionVariant2 | ViewActionVariant3


ViewActions: TypeAlias = list[ViewAction]


class ViewComponentVariant25(TypedDict):
    id: CommonNonBlankString
    type: Literal["button"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    on: NotRequired[ViewActions]
    is_local: NotRequired[bool]
    label: CommonNonBlankString
    action: Literal["activate", "submit"]
    variant: NotRequired[Literal["primary", "secondary", "destructive"]]
    is_disabled: bool
    is_selected: NotRequired[bool]
    reveals: NotRequired[ViewReveals]
    icon: NotRequired[ViewCommandIcon]
    clicks: NotRequired[int]


class ViewComponentVariant26(TypedDict):
    id: CommonNonBlankString
    type: Literal["divider"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]


class ViewComponentVariant17(TypedDict):
    """A button that opens a list of commands. Each button child is one command and
    sends its own `activate` event. A button with `is_selected` is the current
    choice, a menu child opens a submenu and a divider separates commands. The label
    names the current choice or the menu; with an icon, the surface shows the icon
    and the label stays the accessible name.
    """

    id: CommonNonBlankString
    type: Literal["menu"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    label: CommonNonBlankString
    icon: NotRequired[ViewCommandIcon]
    children: list[
        ViewComponentVariant17 | ViewComponentVariant25 | ViewComponentVariant26
    ]


class ViewComponentVariant18OptionsItem(TypedDict):
    value: CommonNonBlankString
    label: CommonNonBlankString
    icon: NotRequired[ViewCommandIcon]


class ViewComponentVariant18(TypedDict):
    """A row of joined choices, like a segmented control. With `is_multiple`, a person
    can choose more than one, and the answer is a list. An option with an icon shows
    only the icon, and its label stays the accessible name.
    """

    id: CommonNonBlankString
    name: CommonNonBlankString
    label: CommonNonBlankString
    description: NotRequired[CommonNonBlankString]
    is_required: bool
    is_secret: NotRequired[Literal[False]]
    default: NotRequired[JSONValue]
    validate: NotRequired[list[JSONValue]]
    options: list[ViewComponentVariant18OptionsItem]
    value: NotRequired[ViewInputValue]
    type: Literal["toggle"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    is_multiple: NotRequired[bool]


class ViewComponentVariant19(TypedDict):
    id: CommonNonBlankString
    type: Literal["paragraph"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    label: NotRequired[CommonNonBlankString]
    text: CommonNonBlankString


class ViewComponentVariant20(TypedDict):
    id: CommonNonBlankString
    type: Literal["heading"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    label: NotRequired[CommonNonBlankString]
    text: CommonNonBlankString
    level: int


ViewCodeStartLine: TypeAlias = int


ViewCodeMarks: TypeAlias = list[int]


class ViewComponentVariant21(TypedDict):
    id: CommonNonBlankString
    type: Literal["code"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    label: NotRequired[CommonNonBlankString]
    text: str
    language: NotRequired[CommonNonBlankString]
    start_line: NotRequired[ViewCodeStartLine]
    marks: NotRequired[ViewCodeMarks]


class ViewTallySegment(TypedDict):
    """One count of a tally, such as the passed tests, with the tone that colours its
    share.
    """

    label: CommonNonBlankString
    count: int
    tone: ViewTone


ViewTallySegments: TypeAlias = list[ViewTallySegment]


ViewTallyTotal: TypeAlias = int


class ViewComponentVariant22(TypedDict):
    """Counts as one bar of coloured shares with a labelled count under it, such as
    passed, failed and skipped tests.
    """

    id: CommonNonBlankString
    type: Literal["tally"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    label: NotRequired[CommonNonBlankString]
    segments: ViewTallySegments
    total: NotRequired[ViewTallyTotal]


class ViewCompareRow(TypedDict):
    """One labelled value of a comparison, such as the expected or the actual value of
    a check.
    """

    label: CommonNonBlankString
    text: str
    tone: NotRequired[ViewTone]
    language: NotRequired[CommonNonBlankString]


ViewCompareRows: TypeAlias = list[ViewCompareRow]


class ViewComponentVariant23(TypedDict):
    """Labelled values one under the other, each on its tone, such as the expected and
    the actual value of a failed check.
    """

    id: CommonNonBlankString
    type: Literal["compare"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    label: NotRequired[CommonNonBlankString]
    rows: ViewCompareRows


ViewSpinnerVariant: TypeAlias = Literal["braille", "dots", "line", "pulse"]


class ViewComponentVariant24(TypedDict):
    id: CommonNonBlankString
    type: Literal["spinner"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    label: NotRequired[CommonNonBlankString]
    text: CommonNonBlankString
    variant: ViewSpinnerVariant
    is_active: bool


class ViewAuthor(TypedDict):
    """Who wrote a message. The host sets it from the authenticated caller; a client
    never sends it.
    """

    kind: Literal["human", "agent", "extension"]
    name: NotRequired[CommonNonBlankString]


class ViewMessage(TypedDict):
    """One posted message of a thread."""

    id: CommonNonBlankString
    author: ViewAuthor
    body: str
    created_at: int
    submission_id: NotRequired[CommonNonBlankString]


class ViewThread(TypedDict):
    """A discussion with stable message ids. `draft` is the saved, unsent text of the
    human. The next message of the session takes each draft and its thread messages,
    and then the draft is removed. An empty draft adds the messages without a note.
    """

    id: CommonNonBlankString
    anchor: NotRequired[ViewAnchor]
    item_id: NotRequired[CommonNonBlankString]
    messages: list[ViewMessage]
    draft: NotRequired[str]
    is_resolved: NotRequired[bool]


class ViewPicture(TypedDict):
    """One picture as base64 data. The data holds at most 2 MiB of picture bytes; JSON
    makes it 4/3 larger. An app always sends `data`; only the picture that the model
    reads has `bytes` in its place. `x-vis-magic` lists the first bytes of each
    media type: a picture matches one list, and each entry of that list is hex bytes
    at an offset. The header may hold at most `x-vis-max-pixels` pixels.
    """

    media_type: Literal["image/png", "image/jpeg", "image/gif", "image/webp"]
    bytes: NotRequired[int]
    data: NotRequired[str]
    width: NotRequired[int]
    height: NotRequired[int]


class ViewComponentVariant28(TypedDict):
    """A picture. With `before`, the surface compares the old picture with the new one."""

    id: CommonNonBlankString
    type: Literal["image"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    label: NotRequired[CommonNonBlankString]
    alt: str
    media_type: Literal["image/png", "image/jpeg", "image/gif", "image/webp"]
    data: NotRequired[str]
    bytes: NotRequired[int]
    width: NotRequired[int]
    height: NotRequired[int]
    before: NotRequired[ViewPicture]


class ViewMedia(TypedDict):
    """One sound or video: base64 `data` with its `media_type`, or a web `url`. The
    data holds at most 8 MiB of media bytes; JSON makes it 4/3 larger. An app sends
    `data` or `url`; only the media that the model reads has `bytes` in place of
    `data`. `x-vis-magic` lists the first bytes of each media type: the data matches
    one list, and each entry of that list is hex bytes at an offset.
    """

    media_type: NotRequired[
        Literal[
            "audio/mpeg",
            "audio/mp4",
            "audio/aac",
            "audio/wav",
            "audio/ogg",
            "audio/flac",
            "audio/webm",
            "video/mp4",
            "video/webm",
            "video/ogg",
        ]
    ]
    bytes: NotRequired[int]
    data: NotRequired[str]
    url: NotRequired[str]


class ViewComponentVariant29(TypedDict):
    """A sound or a video that the person plays: base64 `data` with its `media_type`,
    or a web `url`. With `before`, the surface also plays the old version. A surface
    plays nothing until the person starts it. The media type starts with the kind.
    """

    id: CommonNonBlankString
    type: Literal["media"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    label: NotRequired[CommonNonBlankString]
    kind: Literal["video", "audio"]
    alt: str
    media_type: NotRequired[
        Literal[
            "audio/mpeg",
            "audio/mp4",
            "audio/aac",
            "audio/wav",
            "audio/ogg",
            "audio/flac",
            "audio/webm",
            "video/mp4",
            "video/webm",
            "video/ogg",
        ]
    ]
    data: NotRequired[str]
    bytes: NotRequired[int]
    url: NotRequired[str]
    before: NotRequired[ViewMedia]


class ViewDiffPreview(TypedDict):
    """The picture, sound or video of one changed file of a diff. With `before`, the
    node also holds the old version. The path is the path of the file in the patch.
    """

    path: CommonNonBlankString
    node: ViewComponentVariant28 | ViewComponentVariant29


class ViewComponentVariant27(TypedDict):
    id: CommonNonBlankString
    type: Literal["diff"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    label: NotRequired[CommonNonBlankString]
    patch: str
    old_revision: NotRequired[CommonNonBlankString]
    new_revision: NotRequired[CommonNonBlankString]
    threads: NotRequired[list[ViewThread]]
    previews: NotRequired[list[ViewDiffPreview]]
    children: NotRequired[
        list[ViewComponentVariant17 | ViewComponentVariant18 | ViewComponentVariant25]
    ]


ViewSceneColor: TypeAlias = str


class ViewSceneMesh(TypedDict):
    """A mesh that one scene declares: triangles in counter-clockwise order seen from
    outside, so a surface can drop the back faces.
    """

    id: CommonNonBlankString
    vertices: list[list[float]]
    faces: list[list[int]]


class ViewSceneObject(TypedDict):
    """One object of a scene: a mesh with a place, a turn, a size and a colour."""

    id: CommonNonBlankString
    mesh: CommonNonBlankString
    x: float
    y: float
    z: float
    rx: float
    ry: float
    rz: float
    scale: float
    color: ViewSceneColor
    is_emissive: bool


class ViewComponentVariant30(TypedDict):
    """A 3D picture that the owner describes and every surface draws. x points right, y
    up and z to the viewer; the camera fits the rectangle from (0, 0) to (width,
    height) at z = 0.
    """

    id: CommonNonBlankString
    label: NotRequired[CommonNonBlankString]
    type: Literal["scene"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    width: float
    height: float
    background: ViewSceneColor
    fov: float
    is_wrapping: bool
    tick_ms: int
    meshes: list[ViewSceneMesh]
    objects: list[ViewSceneObject]


ViewCanvasFlow: TypeAlias = Literal["auto", "right", "down"]


ViewCanvasPattern: TypeAlias = Literal["dots", "grid", "lines", "plain"]


ViewCanvasKind: TypeAlias = Literal["card", "shape", "note", "frame", "text"]


ViewCanvasShape: TypeAlias = Literal[
    "rectangle",
    "rounded",
    "pill",
    "ellipse",
    "diamond",
    "hexagon",
    "parallelogram",
    "cylinder",
    "document",
]


ViewCanvasColor: TypeAlias = Literal[
    "gray",
    "red",
    "orange",
    "yellow",
    "green",
    "teal",
    "blue",
    "purple",
    "pink",
]


ViewCanvasFill: TypeAlias = Literal["none", "soft", "solid"]


ViewCanvasLine: TypeAlias = Literal[
    "solid",
    "dashed",
    "dotted",
    "double",
    "thick",
    "none",
]


ViewCanvasSize: TypeAlias = Literal["small", "medium", "large"]


ViewAppIcon: TypeAlias = Literal[
    "app",
    "review",
    "code",
    "terminal",
    "files",
    "search",
    "git",
    "branch",
    "checklist",
    "chart",
    "dashboard",
    "activity",
    "calendar",
    "clock",
    "mail",
    "chat",
    "users",
    "globe",
    "database",
    "cloud",
    "server",
    "shield",
    "lock",
    "key",
    "settings",
    "tools",
    "rocket",
    "flask",
    "music",
    "image",
    "book",
    "lightning",
    "board",
]


class ViewCanvasPicture(TypedDict):
    """A picture in an item, as base64 data. It follows the rules of `picture` and
    counts in the picture bytes of the view.
    """

    alt: str
    media_type: Literal["image/png", "image/jpeg", "image/gif", "image/webp"]
    data: NotRequired[str]
    bytes: NotRequired[int]
    width: NotRequired[int]
    height: NotRequired[int]
    fit: NotRequired[Literal["cover", "contain"]]


class ViewCanvasMedia(TypedDict):
    """A video or a sound in an item, by its web address. A surface loads nothing until
    the person starts it.
    """

    kind: Literal["video", "audio"]
    url: str
    alt: CommonNonBlankString


ViewCanvasAnimation: TypeAlias = Literal["pulse", "glow", "bounce", "shake"]


ViewCanvasRoute: TypeAlias = Literal["curve", "straight", "elbow"]


ViewCanvasMark: TypeAlias = Literal[
    "none",
    "arrow",
    "triangle",
    "circle",
    "diamond",
    "bar",
]


ViewCanvasEdgeAnimation: TypeAlias = Literal["flow", "dash", "dot", "pulse"]


ViewCanvasEdge = TypedDict(
    "ViewCanvasEdge",
    {
        "from": "CommonNonBlankString",
        "label": "NotRequired[CommonNonBlankString]",
        "tone": "NotRequired[ViewTone]",
        "is_active": "NotRequired[bool]",
        "route": "NotRequired[ViewCanvasRoute]",
        "line": "NotRequired[ViewCanvasLine]",
        "color": "NotRequired[ViewCanvasColor]",
        "start_mark": "NotRequired[ViewCanvasMark]",
        "end_mark": "NotRequired[ViewCanvasMark]",
        "animation": "NotRequired[ViewCanvasEdgeAnimation]",
    },
)


class ViewCanvasCard(TypedDict):
    """One item of a canvas. An append with the id of an item replaces that whole item."""

    id: CommonNonBlankString
    title: CommonNonBlankString
    text: NotRequired[str]
    meta: NotRequired[CommonNonBlankString]
    tone: NotRequired[ViewTone]
    badges: NotRequired[list[CommonNonBlankString]]
    column: NotRequired[float]
    row: NotRequired[float]
    kind: NotRequired[ViewCanvasKind]
    shape: NotRequired[ViewCanvasShape]
    color: NotRequired[ViewCanvasColor]
    fill: NotRequired[ViewCanvasFill]
    border: NotRequired[ViewCanvasLine]
    size: NotRequired[ViewCanvasSize]
    icon: NotRequired[ViewAppIcon]
    picture: NotRequired[ViewCanvasPicture]
    media: NotRequired[ViewCanvasMedia]
    caption: NotRequired[str]
    progress: NotRequired[float]
    animation: NotRequired[ViewCanvasAnimation]
    parent: NotRequired[CommonNonBlankString]
    edges: NotRequired[list[ViewCanvasEdge]]


class ViewComponentVariant31ThreadsItem(TypedDict):
    """A discussion with stable message ids. `draft` is the saved, unsent text of the
    human. The next message of the session takes each draft and its thread messages,
    and then the draft is removed. An empty draft adds the messages without a note.
    """

    id: CommonNonBlankString
    anchor: NotRequired[ViewAnchor]
    item_id: CommonNonBlankString
    messages: list[ViewMessage]
    draft: NotRequired[str]
    is_resolved: NotRequired[bool]


class ViewComponentVariant31(TypedDict):
    """A board of items with arrows between them, which a person can pan and zoom. An
    item is a card, a shape, a sticky note, a comment, a frame or a text. A surface
    puts the items in steps: an item goes one step after the last item that it comes
    from. `column` and `row` put an item in a fixed place.
    """

    id: CommonNonBlankString
    label: NotRequired[CommonNonBlankString]
    type: Literal["canvas"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    zoom: NotRequired[float]
    focus: NotRequired[str]
    is_locked: NotRequired[bool]
    flow: NotRequired[ViewCanvasFlow]
    pattern: NotRequired[ViewCanvasPattern]
    is_selectable: NotRequired[bool]
    selected_ids: NotRequired[list[CommonNonBlankString]]
    cards: list[ViewCanvasCard]
    threads: NotRequired[list[ViewComponentVariant31ThreadsItem]]


class ViewComponentVariant32(TypedDict):
    id: CommonNonBlankString
    type: Literal["thread"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    label: NotRequired[CommonNonBlankString]
    anchor: NotRequired[ViewAnchor]
    messages: list[ViewMessage]
    draft: NotRequired[str]
    is_resolved: NotRequired[bool]


class ViewComponentVariant33(TypedDict):
    id: CommonNonBlankString
    name: CommonNonBlankString
    label: CommonNonBlankString
    description: NotRequired[CommonNonBlankString]
    placeholder: NotRequired[CommonNonBlankString]
    is_required: bool
    is_secret: NotRequired[Literal[False]]
    default: NotRequired[JSONValue]
    validate: NotRequired[list[JSONValue]]
    value: NotRequired[ViewInputValue]
    type: Literal["checkbox"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]


ViewDatetimeText: TypeAlias = str


ViewDatetimeMode: TypeAlias = Literal["date", "time", "datetime"]


class ViewComponentVariant34(TypedDict):
    id: CommonNonBlankString
    name: CommonNonBlankString
    label: CommonNonBlankString
    description: NotRequired[CommonNonBlankString]
    placeholder: NotRequired[CommonNonBlankString]
    is_required: bool
    is_secret: NotRequired[Literal[False]]
    default: NotRequired[ViewDatetimeText]
    validate: NotRequired[list[JSONValue]]
    mode: ViewDatetimeMode
    min: NotRequired[ViewDatetimeText]
    max: NotRequired[ViewDatetimeText]
    value: NotRequired[ViewInputValue]
    type: Literal["datetime"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]


class ViewComponentVariant35(TypedDict):
    id: CommonNonBlankString
    name: CommonNonBlankString
    label: CommonNonBlankString
    description: NotRequired[CommonNonBlankString]
    placeholder: NotRequired[CommonNonBlankString]
    is_required: bool
    is_secret: NotRequired[Literal[False]]
    default: NotRequired[JSONValue]
    validate: NotRequired[list[JSONValue]]
    min_length: NotRequired[int]
    max_length: NotRequired[int]
    value: NotRequired[ViewInputValue]
    type: Literal["multiline"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]


class ViewComponentVariant36(TypedDict):
    id: CommonNonBlankString
    name: CommonNonBlankString
    label: CommonNonBlankString
    description: NotRequired[CommonNonBlankString]
    placeholder: NotRequired[CommonNonBlankString]
    is_required: bool
    is_secret: NotRequired[Literal[True]]
    default: NotRequired[JSONValue]
    validate: NotRequired[list[JSONValue]]
    min_length: int
    max_length: int
    value: NotRequired[ViewInputValue]
    type: Literal["otp"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]


class ViewComponentVariant37(TypedDict):
    id: CommonNonBlankString
    name: CommonNonBlankString
    label: CommonNonBlankString
    description: NotRequired[CommonNonBlankString]
    placeholder: NotRequired[CommonNonBlankString]
    is_required: bool
    is_secret: NotRequired[Literal[True]]
    default: NotRequired[JSONValue]
    validate: NotRequired[list[JSONValue]]
    min_length: NotRequired[int]
    max_length: NotRequired[int]
    value: NotRequired[ViewInputValue]
    type: Literal["password"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]


class ViewComponentVariant38(TypedDict):
    id: CommonNonBlankString
    name: CommonNonBlankString
    label: CommonNonBlankString
    description: NotRequired[CommonNonBlankString]
    placeholder: NotRequired[CommonNonBlankString]
    is_required: bool
    is_secret: NotRequired[Literal[False]]
    default: NotRequired[JSONValue]
    validate: NotRequired[list[JSONValue]]
    min_length: NotRequired[int]
    max_length: NotRequired[int]
    value: NotRequired[ViewInputValue]
    icon: NotRequired[ViewCommandIcon]
    type: Literal["plaintext"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]


class ViewComponentVariant39(TypedDict):
    id: CommonNonBlankString
    name: CommonNonBlankString
    label: CommonNonBlankString
    description: NotRequired[CommonNonBlankString]
    placeholder: NotRequired[CommonNonBlankString]
    is_required: bool
    is_secret: NotRequired[Literal[False]]
    default: NotRequired[JSONValue]
    validate: NotRequired[list[JSONValue]]
    min: float
    max: float
    step: float
    value: NotRequired[ViewInputValue]
    type: Literal["range"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]


class ViewComponentVariant40OptionsItem(TypedDict):
    value: CommonNonBlankString
    label: CommonNonBlankString


class ViewComponentVariant40(TypedDict):
    """With `is_multiple`, a person can choose more than one option, and the answer is
    a list in option order. Without it, the answer is one value or null. For a
    single select, from `x-vis-fold-at` options on, a client shows the field as one
    line that opens a list. The client fits the list height to its screen.
    """

    id: CommonNonBlankString
    name: CommonNonBlankString
    label: CommonNonBlankString
    description: NotRequired[CommonNonBlankString]
    placeholder: NotRequired[CommonNonBlankString]
    is_required: bool
    is_secret: NotRequired[Literal[False]]
    default: NotRequired[JSONValue]
    validate: NotRequired[list[JSONValue]]
    options: list[ViewComponentVariant40OptionsItem]
    value: NotRequired[ViewInputValue]
    type: Literal["select"]
    is_growing: NotRequired[ViewIsGrowing]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]
    display: NotRequired[Literal["menu", "radio"]]
    is_multiple: NotRequired[bool]


class ViewEachSortKeysValue(TypedDict):
    path: ViewStatePath
    kind: NotRequired[Literal["text", "number"]]


class ViewEachSort(TypedDict):
    """Local sorting of an `each`. The `state` slot holds null for the owner's order,
    or `{"by": key, "dir": "asc" | "desc"}`. `$sort` actions change it. The sort is
    stable; a missing value or a value of another kind sorts last. Text compares by
    UTF-16 code units, numbers as numbers. `$index` stays the place in the owner's
    order.
    """

    state: ViewStatePath
    keys: dict[str, ViewEachSortKeysValue]


class ViewComponentVariant41(TypedDict):
    """Repeats its children for each item of the `items` list. The client builds one
    copy per item, keyed by the `key` path of the item; a child's id becomes `<each
    id>/<key>/<child id>`. A press in a copy sends the template id and `copy`: the
    each id and the item key. Only buttons and cards act in a copy. At most 500
    items show.
    """

    id: CommonNonBlankString
    type: Literal["each"]
    is_growing: NotRequired[ViewIsGrowing]
    label: NotRequired[CommonNonBlankString]
    items: ViewExpr
    key: ViewStatePath
    empty: NotRequired[CommonNonBlankString]
    sort: NotRequired[ViewEachSort]
    is_reorderable: NotRequired[bool]
    children: list[ViewComponent]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]


class ViewComponentVariant42(TypedDict):
    """Shows one child at a time. Each child is a tab, named by its label. Switching
    tabs is local: it sends nothing to the owner.
    """

    id: CommonNonBlankString
    type: Literal["tabs"]
    is_growing: NotRequired[ViewIsGrowing]
    label: NotRequired[CommonNonBlankString]
    state: NotRequired[ViewStatePath]
    default: NotRequired[CommonNonBlankString]
    children: list[ViewComponent]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]


class ViewComponentVariant43(TypedDict):
    """A round mark with the initials of `text`, the name of a person or an agent."""

    id: CommonNonBlankString
    type: Literal["avatar"]
    is_growing: NotRequired[ViewIsGrowing]
    text: CommonNonBlankString
    tone: NotRequired[ViewTone]
    size: NotRequired[Literal["small", "medium", "large"]]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]


class ViewComponentVariant44(TypedDict):
    """A placeholder for content that is loading."""

    id: CommonNonBlankString
    type: Literal["skeleton"]
    is_growing: NotRequired[ViewIsGrowing]
    lines: NotRequired[int]
    variant: NotRequired[Literal["text", "block"]]
    when: NotRequired[ViewExpr]
    bind: NotRequired[ViewBind]
    hint: NotRequired[ViewHint]


ViewComponent: TypeAlias = (
    ViewComponentVariant1
    | ViewComponentVariant2
    | ViewComponentVariant3
    | ViewComponentVariant4
    | ViewComponentVariant5
    | ViewComponentVariant6
    | ViewComponentVariant7
    | ViewComponentVariant8
    | ViewComponentVariant9
    | ViewComponentVariant10
    | ViewComponentVariant11
    | ViewComponentVariant12
    | ViewComponentVariant13
    | ViewComponentVariant14
    | ViewComponentVariant15
    | ViewComponentVariant16
    | ViewComponentVariant17
    | ViewComponentVariant18
    | ViewComponentVariant19
    | ViewComponentVariant20
    | ViewComponentVariant21
    | ViewComponentVariant22
    | ViewComponentVariant23
    | ViewComponentVariant24
    | ViewComponentVariant25
    | ViewComponentVariant26
    | ViewComponentVariant27
    | ViewComponentVariant28
    | ViewComponentVariant29
    | ViewComponentVariant30
    | ViewComponentVariant31
    | ViewComponentVariant32
    | ViewComponentVariant33
    | ViewComponentVariant34
    | ViewComponentVariant35
    | ViewComponentVariant36
    | ViewComponentVariant37
    | ViewComponentVariant38
    | ViewComponentVariant39
    | ViewComponentVariant40
    | ViewComponentVariant41
    | ViewComponentVariant42
    | ViewComponentVariant43
    | ViewComponentVariant44
)


class ViewView(TypedDict):
    title: CommonNonBlankString
    description: NotRequired[CommonNonBlankString]
    state: NotRequired[ViewViewState]
    nodes: list[ViewComponent]


class ViewElided(TypedDict):
    node_id: CommonNonBlankString
    items: int


class ViewLiveResult(TypedDict):
    view_id: CommonNonBlankString
    is_completed: bool
    reason: ViewSettlementReason
    is_from_human: bool
    note: NotRequired[str]
    view: ViewView
    elided: NotRequired[list[ViewElided]]
    summary: NotRequired[CommonNonBlankString]
    artifact_id: NotRequired[CommonNonBlankString]
    error: NotRequired[CommonNonBlankString]


ViewEnding: TypeAlias = ViewLiveResult | str


class SdkViewEvents(TypedDict):
    events: list[SdkViewEvent]
    cursor: int
    is_open: NotRequired[bool]
    seq: NotRequired[int]
    result: NotRequired[ViewEnding]
    is_stale: NotRequired[bool]
    view_id: NotRequired[str]


class SdkViewWatchReply(TypedDict):
    watch_id: NotRequired[str]
    readiness: NotRequired[Literal["changed", "event", "closed", "cancelled"]]
    result: NotRequired[ViewEnding]


AppDoorAnswer: TypeAlias = dict[str, JSONValue]


class SdkViewStatus(TypedDict):
    view_id: str
    is_open: bool
    seq: NotRequired[int]
    result: NotRequired[ViewEnding]


class ViewLiveOwner(TypedDict):
    """Host-stamped Activity invocation and optional persistent history that own a live
    view.
    """

    invocation_id: str
    activity_id: NotRequired[str]


ViewPlacement: TypeAlias = Literal["inline", "panel", "attachment"]


class ViewAppSurfaces(TypedDict):
    inline: NotRequired[bool]
    session: NotRequired[Literal["sidebar", "chat", "off"]]


ViewAppScope: TypeAlias = Literal["session", "global"]


ViewShortcutKey: TypeAlias = (
    str
    | Literal[
        "Enter",
        "Space",
        "Backspace",
        "Delete",
        "ArrowUp",
        "ArrowDown",
        "ArrowLeft",
        "ArrowRight",
        "Home",
        "End",
        "PageUp",
        "PageDown",
    ]
)


class ViewShortcutVariant1(TypedDict):
    """One app shortcut. It sends the `action` id to the owner code, or presses the
    button or selectable card `node_id` like a click.
    """

    key: ViewShortcutKey
    label: NotRequired[str]
    action: str


class ViewShortcutVariant2(TypedDict):
    """One app shortcut. It sends the `action` id to the owner code, or presses the
    button or selectable card `node_id` like a click.
    """

    key: ViewShortcutKey
    label: NotRequired[str]
    node_id: CommonNonBlankString


ViewShortcut: TypeAlias = ViewShortcutVariant1 | ViewShortcutVariant2


ViewIdempotencyKey: TypeAlias = str


ViewSubmissionStatus: TypeAlias = Literal[
    "accepted",
    "delivered",
    "processing",
    "answered",
    "failed",
]


class ViewSubmissionValuesItem(TypedDict):
    node_id: CommonNonBlankString
    value: ViewInputValue


class ViewSubmission(TypedDict):
    """The host receipt of one Send. The id stays the same for every retry with the
    same idempotency key.
    """

    id: CommonNonBlankString
    idempotency_key: ViewIdempotencyKey
    node_id: NotRequired[CommonNonBlankString]
    status: ViewSubmissionStatus
    created_at: int
    updated_at: int
    values: NotRequired[list[ViewSubmissionValuesItem]]
    comments: NotRequired[list[ViewSubmissionComment]]
    revision: NotRequired[CommonNonBlankString]
    note: NotRequired[str]


ViewLogLevel: TypeAlias = Literal["debug", "info", "warn", "error"]


class ViewLogEntry(TypedDict):
    """One entry of the debug log of an app. The host numbers the entries and stamps
    the time. A writer may send longer text: the host cuts it by code points. A long
    `message` keeps its start and ends with `…`. A long `detail` keeps its start and
    its end, joined by a line with `…`. A blank `detail` is dropped.
    """

    seq: int
    at: int
    level: ViewLogLevel
    source: Literal["app", "host"]
    message: str
    detail: NotRequired[str]


class ViewLiveView(TypedDict):
    id: CommonNonBlankString
    owner: NotRequired[ViewLiveOwner]
    task_id: NotRequired[CommonNonBlankString]
    title: CommonNonBlankString
    description: NotRequired[CommonNonBlankString]
    state: NotRequired[ViewViewState]
    source: NotRequired[CommonNonBlankString]
    session_id: NotRequired[CommonNonBlankString]
    placement: NotRequired[ViewPlacement]
    key: NotRequired[CommonNonBlankString]
    extension: NotRequired[CommonNonBlankString]
    surfaces: NotRequired[ViewAppSurfaces]
    icon: NotRequired[ViewAppIcon]
    settings_name: NotRequired[CommonNonBlankString]
    settings_key: NotRequired[str]
    scope: NotRequired[ViewAppScope]
    is_persistent: NotRequired[bool]
    is_stale: NotRequired[bool]
    is_reconnectable: NotRequired[bool]
    is_archived: NotRequired[bool]
    is_closed: NotRequired[bool]
    channel_ids: list[CommonNonBlankString]
    nodes: list[ViewComponent]
    shortcuts: NotRequired[list[ViewShortcut]]
    header: NotRequired[list[CommonNonBlankString]]
    agent_note: NotRequired[str]
    submissions: NotRequired[list[ViewSubmission]]
    log: NotRequired[list[ViewLogEntry]]
    timeout_ms: int
    seq: int
    created_at: int


class SdkViewState(TypedDict):
    view_id: str
    is_open: bool
    view: NotRequired[ViewLiveView]
    result: NotRequired[ViewEnding]


class SdkShell(TypedDict):
    shell: Literal["bash", "pwsh"]
    id: str
    name: str
    session_id: str
    command: NotRequired[str | None]
    cwd: NotRequired[str | None]
    pid: NotRequired[int | None]
    status: str
    stdout: NotRequired[str]
    stdout_omitted_chars: NotRequired[int]
    stderr: NotRequired[str]
    stderr_omitted_chars: NotRequired[int]
    timed_out: NotRequired[bool]
    timeout_ms: NotRequired[int | None]
    exit: NotRequired[int | None]


class SdkShellList(TypedDict):
    shell: list[SdkShell]


class ShellResultShellText(TypedDict):
    """One part of the text of a stream. Offsets are bytes of the stream."""

    text: str
    next: int
    size: int


ShellText: TypeAlias = ShellResultShellText


class SdkShellIo(TypedDict):
    id: str
    status: NotRequired[str]


class SdkFsBytes(TypedDict):
    value: str


class SdkFsText(TypedDict):
    value: str


class SdkFsCount(TypedDict):
    value: int


class SdkFsNames(TypedDict):
    value: list[str]


class SdkNullValue(TypedDict):
    value: None


class SdkFsBoolean(TypedDict):
    value: bool


class SdkFsMetadataValue1(TypedDict):
    kind: Literal["file", "directory", "other"]
    size: int
    mtime: float


class SdkFsMetadata(TypedDict):
    value: SdkFsMetadataValue1 | None


class SdkStateEntries(TypedDict):
    value: dict[str, JSONValue]


class SdkStateEntry(TypedDict):
    found: bool
    value: JSONValue


class SdkValue(TypedDict):
    value: JSONValue


class SdkSecretValue(TypedDict):
    value: str | None


SecretName: TypeAlias = str


SecretSource: TypeAlias = Literal["user", "detected", "config", "extension"]


Reach: TypeAlias = Literal["session", "global"]


class SecretInfo(TypedDict):
    """A secret without its value."""

    name: SecretName
    kind: str
    source: SecretSource
    scope: Reach
    hosts: list[str] | None
    created_at: int


class SecretList(TypedDict):
    secrets: list[SecretInfo]


class ClientCallsCallsItem(TypedDict):
    id: str
    name: str
    args: list[JSONValue]
    kwargs: dict[str, JSONValue]


class ClientCalls(TypedDict):
    calls: list[ClientCallsCallsItem]


class DocsSearchIndexPagesItem(TypedDict):
    title: str
    section: str
    heading: str
    href: str
    text: str


class DocsSearchIndex(TypedDict):
    pages: list[DocsSearchIndexPagesItem]


class ProtocolInfo(TypedDict):
    """The protocol numbers and build of the gateway."""

    build: str | None
    min_client: int
    min_gateway: int
    protocol: int
    version: str
    dev: bool


ConfigMachineName: TypeAlias = str


class Health(TypedDict):
    """The gateway ID, protocol and optional machine name."""

    status: Literal["ok"]
    id: str
    protocol: ProtocolInfo
    machine_name: NotRequired[ConfigMachineName]
    require_token: NotRequired[bool]
    secret_match: NotRequired[bool]


class GatewayMetricsPerSessionValue(TypedDict):
    turns: int
    tokens_input: int
    tokens_output: int
    cost_total: float


class GatewayMetricsAuthRefresh(TypedDict):
    window_ms: int
    max_per_window: int
    refreshes_in_window: dict[str, int]
    breaker_open: list[str]


class GatewayMetrics(TypedDict):
    turns_total: int
    turns_failed: int
    tokens_input: int
    tokens_output: int
    duration_ms_total: int
    sessions_tracked: int
    turns_running: int
    turns_executing: int
    turns_waiting: int
    turns_queued: int
    turn_concurrency_limit: int
    replay_events_retained: int
    env_cache_size: int
    extension_scopes: int
    extension_workers: int
    extension_processes: int
    heap_used_bytes: int
    process_rss_bytes: int
    heap_committed_bytes: int
    heap_max_bytes: int
    gc_count_total: int
    gc_time_ms_total: int
    thread_count: int
    gateway_client_leases: int
    gateway_sse_clients: int
    gateway_client_registrations_total: int
    gateway_client_releases_total: int
    gateway_client_replacements_total: int
    gateway_client_leases_reaped_total: int
    gateway_client_dead_reaped_total: int
    gateway_client_duplicates_reaped_total: int
    cost_total: float
    env_memory_pressure: bool
    per_session: dict[str, GatewayMetricsPerSessionValue]
    auth_refresh: GatewayMetricsAuthRefresh


class OpenapiDocument(TypedDict):
    openapi: str
    info: NotRequired[dict[str, JSONValue]]
    paths: dict[str, JSONValue]


class GatewayStatus(TypedDict):
    """The gateway status map. The engine adds fields."""

    status: NotRequired[Literal["running", "stopped"]]
    id: NotRequired[str | None]
    pid: NotRequired[int | None]
    port: NotRequired[int | None]
    protocol: ProtocolInfo
    keep_awake: NotRequired[Literal["active", "inactive", "unavailable"]]
    running_turns: NotRequired[int]
    sse_clients: NotRequired[int]
    managed: NotRequired[bool]


class GatewayStop(TypedDict):
    stopping: bool
    status: GatewayStatus


class GatewayDrain(TypedDict):
    """Counts of the turns that a drain parked, forced and left running."""

    parked: int
    forced: int
    running: int


class AppList(TypedDict):
    views: list[dict[str, JSONValue]]


class SdkViewResult(TypedDict):
    view_id: str
    is_open: bool
    events_cursor: int
    view: ViewLiveView


class AppViewVariant1(TypedDict):
    view: dict[str, JSONValue]


class ViewViewDeltaPatchOpsItem(TypedDict):
    op: CommonNonBlankString


class ViewViewDeltaPatch(TypedDict):
    """A `live_patch`. An operation comes without each key that a splice gives."""

    view_id: CommonNonBlankString
    seq: int
    ops: list[ViewViewDeltaPatchOpsItem]


class ViewStringEdit(TypedDict):
    """One change of a string. At `start`, `delete` UTF-16 code units of the base
    string go out and `insert` comes in. `start` counts in the base string.
    """

    start: int
    delete: int
    insert: str


class ViewPatchSplice(TypedDict):
    """A long string of one `set` or `add-node` operation, as edits of a base string.
    The operation comes without the key. The base is the string that the node has
    for the key before the operation. For a node that an earlier operation of the
    frame removed, the base is the string that the node had when the frame started.
    """

    op_index: int
    node_id: NotRequired[CommonNonBlankString]
    key: CommonNonBlankString
    base_hash: int
    edits: list[ViewStringEdit]


class ViewViewDelta(TypedDict):
    """One published frame of an app, as a read with `since` gives it. A string with
    more characters than `x-vis-splice-above-chars` comes as a `patch_splice` when
    the node had a string of that length before. The gateway keeps the newest frames
    of an app while their strings hold at most `x-vis-chars-kept` characters. It
    answers the whole view when the frames hold more characters than the view.
    """

    first_seq: int
    patch: ViewViewDeltaPatch
    splices: list[ViewPatchSplice]


class AppViewVariant2(TypedDict):
    patches: list[ViewViewDelta]


AppView: TypeAlias = AppViewVariant1 | AppViewVariant2


class ViewOutcome(TypedDict):
    is_accepted: bool
    seq: NotRequired[int]
    revision: NotRequired[str]
    node_id: NotRequired[str]
    reason: NotRequired[
        Literal[
            "closed",
            "conflict",
            "disabled",
            "disconnected",
            "invalid",
            "invalid_values",
            "missing_values",
            "not_cancellable",
            "not_reorderable",
            "stale",
            "stale_revision",
            "unbound",
            "unknown_item",
            "unknown_node",
            "unsupported",
        ]
        | None
    ]
    action: NotRequired[str]
    view_id: NotRequired[str]
    submission: NotRequired[ViewSubmission]
    item_ids: NotRequired[list[str]]
    key: NotRequired[str]
    thread_id: NotRequired[str]
    errors: NotRequired[dict[str, str]]


class ProtocolCompatibility(TypedDict):
    behind: int | None
    client_min_gateway: int | None
    client_name: str
    client_protocol: int | None
    client_version: str | None
    gateway_min_client: int
    gateway_protocol: int
    gateway_version: str
    is_compatible: bool
    reason: str
    upgrade: str | None


class CapabilitiesFeaturesChat(TypedDict):
    enabled: bool


class AttachmentCapabilities(TypedDict):
    enabled: bool
    transport: Literal["inline-base64"]
    media_types: list[str]
    video_media_types: NotRequired[list[str]]
    audio_media_types: NotRequired[list[str]]
    max_files: int
    max_file_bytes: int
    max_video_bytes: int
    max_audio_bytes: int


class CapabilitySpeechModelLicensesItem(TypedDict):
    asset: str
    license: str
    notice: NotRequired[str]
    source_url: NotRequired[str]


class CapabilitySpeechModel(TypedDict):
    """Whether a speech model can work now. Without its files, POST on the model route
    starts the download.
    """

    status: Literal["absent", "downloading", "ready", "failed", "unavailable"]
    progress: NotRequired[int]
    phase: NotRequired[str]
    reason: NotRequired[str]
    error: NotRequired[str | None]
    licenses: NotRequired[list[CapabilitySpeechModelLicensesItem]]


class CapabilityVoiceEngine(TypedDict):
    id: str
    label: str | None
    is_voice_import: NotRequired[bool]


class CapabilityVoice(TypedDict):
    enabled: bool
    transcription: Literal["gateway-local"]
    transport: Literal["audio/wav"]
    is_async: bool
    progress: Literal["sse"]
    phases: list[str]
    model: CapabilitySpeechModel
    selected: str | None
    progress_event: Literal["voice.job"]
    engines: list[CapabilityVoiceEngine]


class CapabilitySpeechVoice(TypedDict):
    id: str
    label: str
    language: NotRequired[str]
    gender: NotRequired[Literal["female", "male"]]
    license: NotRequired[str]
    notice: NotRequired[str]
    source_url: NotRequired[str]
    is_opt_in: NotRequired[bool]
    clip_text: NotRequired[str]
    is_imported: NotRequired[bool]
    model: NotRequired[CapabilitySpeechModel]
    is_sample_ready: NotRequired[bool]
    is_sample_preparable: NotRequired[bool]


class CapabilitySpeechEngine(TypedDict):
    id: str
    label: str | None
    is_voice_import: NotRequired[bool]
    voices: NotRequired[list[CapabilitySpeechVoice]]


class CapabilitySpeech(TypedDict):
    is_enabled: bool
    synthesis: Literal["gateway-local"]
    transport: Literal["audio/wav"]
    is_async: bool
    progress: Literal["sse"]
    phases: list[str]
    model: CapabilitySpeechModel
    selected: str | None
    progress_event: Literal["speech.job"]
    inline_max_chars: int
    max_chars: int
    engines: list[CapabilitySpeechEngine]


class CapabilityPushApns(TypedDict):
    is_available: bool
    environment: str
    topic: str | None
    missing: list[str]
    key_source: str


class CapabilityPushFcm(TypedDict):
    is_available: bool
    project_id: str | None
    source: str | None
    missing: list[str]


class CapabilityPushWebPush(TypedDict):
    is_available: bool
    application_server_key: str | None
    subject: str
    source: str | None
    missing: list[str]


class CapabilityPushRelay(TypedDict):
    is_available: bool
    url: str | None
    source: str
    is_insecure: bool


class CapabilityPush(TypedDict):
    is_available: bool
    provider: str
    environment: str
    topic: str | None
    missing: list[str]
    apns: CapabilityPushApns
    fcm: CapabilityPushFcm
    web_push: CapabilityPushWebPush
    relay: CapabilityPushRelay
    devices: int


class CapabilitiesFeatures(TypedDict):
    chat: CapabilitiesFeaturesChat
    attachments: AttachmentCapabilities
    voice: CapabilityVoice
    speech: CapabilitySpeech
    push: CapabilityPush


class Capabilities(TypedDict):
    version: int
    protocol: ProtocolInfo
    addresses: NotRequired[list[str]]
    compatibility: NotRequired[ProtocolCompatibility]
    owner_turn_wait: NotRequired[bool]
    session_create_client_extensions: NotRequired[bool]
    session_runtime_selection: NotRequired[bool]
    attachment_update_event: NotRequired[Literal["turn.attachment_updated"]]
    features: CapabilitiesFeatures


RuntimePackageRuntimeId: TypeAlias = str


RuntimeRuntimeId: TypeAlias = RuntimePackageRuntimeId


RuntimeDisplayLanguage: TypeAlias = str


class RuntimeRuntimeDescriptor(TypedDict):
    """A runtime that the gateway knows about."""

    id: RuntimeRuntimeId
    display_name: str
    language: RuntimeDisplayLanguage
    version: str
    guest_protocol: int
    tool_name: str
    persistence: Literal["persistent", "ephemeral"]
    available: bool


class RuntimeList(TypedDict):
    runtimes: list[RuntimeRuntimeDescriptor]


class ClientLeaseExtensions(TypedDict):
    packages: list[JSONValue]
    stage: str


class ClientLease(TypedDict):
    client_id: str
    status: GatewayStatus
    extensions: NotRequired[ClientLeaseExtensions]


class ClientRelease(TypedDict):
    released: bool
    status: NotRequired[GatewayStatus]


class Device(TypedDict):
    """One registered device. Its token and grant never leave the gateway."""

    token_preview: str
    is_relayed: bool
    relay_url: str | None
    platform: str
    environment: str
    client: str
    client_version: str | None
    label: str | None
    bundle_id: str | None
    registered_at: int
    last_seen: int


class Devices(TypedDict):
    devices: list[Device]
    push: CapabilityPush


class DeviceRegistered(TypedDict):
    device: Device
    push: CapabilityPush


class Removed(TypedDict):
    is_removed: bool


class DeviceTestResultsItem(TypedDict):
    """What the push service of one device answered."""

    token_preview: str
    status: int
    reason: str
    is_delivered: bool


class DeviceTest(TypedDict):
    results: list[DeviceTestResultsItem]
    push: CapabilityPush


AttachSessionId: TypeAlias = str


AttachId: TypeAlias = int


class AttachSelector(TypedDict):
    session_id: AttachSessionId
    attach_id: AttachId


class AttachResponse(TypedDict):
    attached: list[AttachSelector]
    detached: list[AttachSessionId]
    missing: list[AttachSessionId]


class SdkEventReceipt(TypedDict):
    delivered: int


class FsEntry(TypedDict):
    name: str
    path: str
    entry_count: int | None
    is_repo: bool
    branch: NotRequired[str | None]
    access: NotRequired[Literal["pending"]]


class FsListing(TypedDict):
    path: str
    parent: str | None
    home: str
    is_truncated: bool
    entries: list[FsEntry]


class MachineOrder(TypedDict):
    machine_ids: list[str]


ToggleScope: TypeAlias = Literal["global", "project", "group", "session"]


class McpServer(TypedDict):
    """One sanitized MCP inventory row."""

    name: str
    transport: Literal["stdio", "sse", "streamable_http"]
    enabled: bool
    is_connected: bool
    status: Literal[
        "connected",
        "disconnected",
        "connecting",
        "unhealthy",
        "disabled",
        "killed",
    ]
    is_managed: bool
    is_killed: NotRequired[bool]
    tools: int
    favicon: NotRequired[str]
    favicon_pending: NotRequired[bool]
    is_authorized: NotRequired[bool]
    needs_auth: NotRequired[bool]
    header_names: NotRequired[list[str]]
    env_names: NotRequired[list[str]]
    command: NotRequired[str]
    args: NotRequired[list[str]]
    cwd: NotRequired[str]
    url: NotRequired[str]
    timeout_ms: NotRequired[int]
    source: NotRequired[ToggleScope]
    is_override: NotRequired[bool]


class McpServers(TypedDict):
    servers: list[McpServer]


class McpDeleted(TypedDict):
    name: str
    is_deleted: Literal[True]


class McpAuthCancelled(TypedDict):
    flow_id: str
    is_cancelled: Literal[True]


class McpAuthFlow(TypedDict):
    """The wire view of one MCP sign-in flow."""

    flow_id: str
    server: str
    kind: Literal["pkce"]
    url: str
    redirect_uri: str
    callback_mode: Literal["loopback", "app"]
    expires_at: int
    status: Literal["pending", "ok", "error"]
    error: NotRequired[str]


class McpTokenStatus(TypedDict):
    """The non-secret view of the stored OAuth tokens of one MCP server."""

    server: str
    is_authorized: bool
    is_expired: bool
    has_refresh_token: bool
    expires_at: int | None
    scope: str | None


class McpTestToolsItem(TypedDict):
    name: str
    description: NotRequired[str | None]


class McpTest(TypedDict):
    name: str
    is_connected: bool
    needs_auth: NotRequired[bool]
    tools: list[McpTestToolsItem]


class ModelsCatalogProvidersItem(TypedDict):
    id: str
    doc: NotRequired[str | None]


class ProviderPricingTier(TypedDict):
    """USD rates per million tokens that apply when a request uses more than
    above_tokens input tokens.
    """

    input: NotRequired[float]
    output: NotRequired[float]
    cache_read: NotRequired[float]
    cache_write: NotRequired[float]
    cache_write_5m: NotRequired[float]
    cache_write_1h: NotRequired[float]
    above_tokens: int


class ProviderPricing(TypedDict):
    """USD rates per million tokens. Cost estimates use the same rates."""

    input: float
    output: float
    cache_read: NotRequired[float]
    cache_write: NotRequired[float]
    cache_write_5m: NotRequired[float]
    cache_write_1h: NotRequired[float]
    tiers: NotRequired[list[ProviderPricingTier]]


class ProviderModelModalities(TypedDict):
    input: list[CommonNonBlankString]
    output: list[CommonNonBlankString]


class ProviderReportStatic(TypedDict):
    rpm: NotRequired[int]
    tpm: NotRequired[int]


class ProviderWindow(TypedDict):
    kind: Literal["calendar", "lifetime", "rolling"]
    unit: NotRequired[Literal["day", "hour", "minute", "month", "week", "year"]]
    size: NotRequired[int]
    duration_ms: NotRequired[int]
    resets_at: NotRequired[int]


class ProviderLimitFooterCell(TypedDict):
    """A cell for the compact footer. Display cells in rank order."""

    rank: int
    text: str
    group_label: NotRequired[str]
    grouped_text: NotRequired[str]


class ProviderLimitPresentation(TypedDict):
    """Quota display values set by the gateway. Display rows in rank order."""

    rank: int
    label: str
    value: str
    summary_text: str
    is_exhausted: bool
    percent_left: NotRequired[int]
    footer: NotRequired[ProviderLimitFooterCell]


class ProviderLimitRow(TypedDict):
    id: CommonNonBlankString
    label: CommonNonBlankString
    scope: Literal["account", "model", "plan", "workspace"]
    subject: NotRequired[dict[str, JSONValue]]
    kind: Literal["credits", "rate", "requests", "sessions", "tokens", "usd"]
    precision: Literal["derived", "estimate", "exact", "unknown"]
    source: Literal["derived", "local", "provider-api", "static"]
    used: NotRequired[float]
    limit: NotRequired[float]
    remaining: NotRequired[float]
    is_unlimited: bool
    note: NotRequired[str]
    window: NotRequired[ProviderWindow]
    presentation: NotRequired[ProviderLimitPresentation]


class ProviderResetCredits(TypedDict):
    """Account-scoped allowance for explicitly confirmed limit resets. Missing
    availability is never zero. Credentials must not appear here.
    """

    status: Literal["error", "ok", "unsupported"]
    available_count: NotRequired[int]
    account_id: NotRequired[CommonNonBlankString]
    message: NotRequired[str]


class ProviderReportDynamic(TypedDict):
    limits: list[ProviderLimitRow]
    quota_mark: NotRequired[str]
    reset_credits: NotRequired[ProviderResetCredits]
    note: NotRequired[str]


class ProviderReportErrorData(TypedDict):
    status: NotRequired[int]


class ProviderReportError(TypedDict):
    type: CommonNonBlankString
    message: CommonNonBlankString
    data: NotRequired[ProviderReportErrorData]


class ProviderReport(TypedDict):
    provider_id: CommonNonBlankString
    status: Literal["error", "ok", "unauthenticated", "unknown-provider", "unsupported"]
    fetched_at: int
    static: ProviderReportStatic
    dynamic: ProviderReportDynamic
    error: NotRequired[ProviderReportError]


class ProviderModel(TypedDict):
    """One model that the pickers show, with price, billing, capabilities and the
    limits report of its provider.
    """

    provider: CommonNonBlankString
    name: CommonNonBlankString
    label: CommonNonBlankString
    family: NotRequired[None | CommonNonBlankString]
    pricing: None | ProviderPricing
    pricing_source: NotRequired[None | Literal["catalog", "provider"]]
    billing: Literal["local", "metered", "subscription"]
    context: NotRequired[None | int]
    input_limit: NotRequired[None | int]
    output_limit: NotRequired[None | int]
    is_reasoning_supported: bool
    reasoning_options: list[CommonNonBlankString]
    is_tools_supported: bool
    is_vision_supported: bool
    modalities: ProviderModelModalities
    knowledge_cutoff: NotRequired[None | CommonNonBlankString]
    release_date: NotRequired[None | CommonNonBlankString]
    is_available: bool
    is_default: bool
    limits: ProviderReport


class ModelsCatalog(TypedDict):
    providers: list[ModelsCatalogProvidersItem]
    models: list[ProviderModel]


class Project(TypedDict):
    id: str
    owner_id: str
    name: str
    color: str | None
    position: int
    session_count: int
    created_at: int
    archived_at: int | None
    root: str | None


SpaceColor: TypeAlias = Literal[
    "slate",
    "blue",
    "green",
    "amber",
    "red",
    "violet",
    "cyan",
    "pink",
]


class SpaceRecord(TypedDict):
    """A Space. It has its own Council log and holds sessions of any project."""

    id: str
    owner_id: str
    name: str
    color: SpaceColor
    active_at: int
    session_count: int
    created_at: int
    archived_at: int | None


class ProjectList(TypedDict):
    projects: list[Project]
    spaces: NotRequired[list[SpaceRecord]]


class ProjectDeleteResult(TypedDict):
    project_id: str
    deleted_session_ids: list[str]
    session_count: int


class ProjectSessionsMoved(TypedDict):
    project_id: str
    count: int


class SpacePage(TypedDict):
    spaces: list[SpaceRecord]
    total: int
    session_total: int
    limit: int | None
    offset: int
    has_more: bool


class SpaceDeleted(TypedDict):
    space_id: str
    scattered_session_ids: list[str]
    deleted_session_ids: list[str]
    session_count: int


GoalStatus: TypeAlias = Literal[
    "active",
    "paused",
    "blocked",
    "budget_limited",
    "complete",
    "cleared",
]


class GoalTransition(TypedDict):
    status: GoalStatus
    changed_at: int
    actor: Literal["user", "model", "gateway"]
    reason: Literal[
        "goal_set",
        "pause_command",
        "resume_command",
        "clear_command",
        "goal_replaced",
        "new_message",
        "model_blocked",
        "model_complete",
        "iteration_limit",
        "turn_failed",
        "turn_cancelled",
    ]
    turn_id: NotRequired[str]


class SessionGoal(TypedDict):
    id: str
    objective: str
    status: GoalStatus
    history: NotRequired[list[GoalTransition]]
    iteration_budget: int | None
    tokens_used: int
    time_used_ms: int
    revision: int
    version: int
    created_at: int
    updated_at: int
    iterations_used: int


class SessionOriginVariant2(TypedDict):
    """The program that created the session. session_id is the session bound to the
    extension, absent for a global extension.
    """

    kind: Literal["extension"]
    extension: str
    session_id: NotRequired[str]


SessionOrigin: TypeAlias = None | SessionOriginVariant2


class SessionTeam(TypedDict):
    """The subagents of a leader session. active counts the queued and running
    children; total counts all children. A subagent session has zero of each.
    """

    active: int
    total: int


SessionRole: TypeAlias = Literal["leader", "subagent"]


CouncilEntryId: TypeAlias = int


class SessionAgent(TypedDict):
    """The agent context of the session: a leader, or a subagent with its task."""

    role: SessionRole
    session_id: str
    leader_id: str
    interactive: bool
    parent_id: NotRequired[str]
    team_id: NotRequired[str]
    task: NotRequired[str]
    task_id: NotRequired[str]
    task_entry_id: NotRequired[CouncilEntryId]
    iterations_used: NotRequired[int]
    status: NotRequired[
        Literal[
            "waiting",
            "queued",
            "running",
            "completed",
            "failed",
            "cancelled",
            "blocked",
        ]
    ]


class AgentsModelPair(TypedDict):
    provider: str
    model: str
    account: NotRequired[str]


RequestKind: TypeAlias = Literal["user", "council"]


class MessageAuthorVariant1(TypedDict):
    kind: Literal["member"]
    label: str


class MessageAuthorVariant2(TypedDict):
    kind: Literal["agent"]
    label: str


class MessageAuthorVariant3(TypedDict):
    kind: Literal["unknown"]


MessageAuthor: TypeAlias = (
    MessageAuthorVariant1 | MessageAuthorVariant2 | MessageAuthorVariant3
)


class TurnCouncilEntry(TypedDict):
    """One Council entry that a turn took."""

    entry_id: int
    thread_id: int
    author: NotRequired[MessageAuthor]
    author_session_id: str
    author_title: NotRequired[str]
    source: str
    title: NotRequired[str | None]
    content: str
    reply_required: NotRequired[bool]
    note: NotRequired[str]


class TurnCouncil(TypedDict):
    """The Council entry that started the turn. The note is plain text for display;
    content is the full entry.
    """

    entry_id: int
    thread_id: int
    author_session_id: str
    author_title: NotRequired[str]
    source: str
    title: NotRequired[str | None]
    content: str
    reply_required: NotRequired[bool]
    note: NotRequired[str]
    entries: NotRequired[list[TurnCouncilEntry]]


TurnOpenStatus: TypeAlias = Literal["queued", "streaming"]


TurnExecutionTerminalStatus: TypeAlias = Literal[
    "completed",
    "failed",
    "cancelled",
    "interrupted",
]


TurnSettledStatus: TypeAlias = (
    TurnExecutionTerminalStatus | Literal["suspended", "sent"]
)


TurnStatus: TypeAlias = TurnOpenStatus | TurnSettledStatus


VoiceSpeechText: TypeAlias = str


class ContentBlockVariant1(TypedDict):
    id: CommonNonBlankString
    type: Literal["conversation"]
    phase: Literal["progress", "answer"]
    text: VoiceSpeechText


class ContentBlockVariant2(TypedDict):
    id: CommonNonBlankString
    type: Literal["visual"]
    markdown: str


class ContentBlockVariant3(TypedDict):
    id: CommonNonBlankString
    type: Literal["silence"]
    reason: Literal["user_requested"]


class ContentBlockVariant4(TypedDict):
    id: CommonNonBlankString
    type: Literal["prose"]
    markdown: str


class ContentBlockVariant5(TypedDict):
    id: CommonNonBlankString
    type: Literal["speech"]
    text: CommonNonBlankString


class ContentBlockVariant6(TypedDict):
    id: CommonNonBlankString
    type: Literal["code"]
    text: str
    language: NotRequired[CommonNonBlankString]


class ContentBlockVariant7(TypedDict):
    id: CommonNonBlankString
    type: Literal["tool"]
    tool: CommonNonBlankString
    status: Literal["cancelled", "completed", "failed", "pending", "running"]
    input: NotRequired[JSONValue]
    output: NotRequired[JSONValue]
    error: NotRequired[JSONValue]


class ContentBlockVariant8(TypedDict):
    id: CommonNonBlankString
    type: Literal["reasoning"]
    text: str
    visibility: NotRequired[Literal["private", "visible"]]


CommonSnakeCaseId: TypeAlias = str


class ContentBlockVariant9AttemptsItem(TypedDict):
    provider: NotRequired[str]
    model: NotRequired[str]
    status: NotRequired[int | str]
    reason: NotRequired[str]


class ContentBlockVariant9(TypedDict):
    id: CommonNonBlankString
    type: Literal["error"]
    code: CommonSnakeCaseId
    message: CommonNonBlankString
    retryable: NotRequired[bool]
    kind: NotRequired[str]
    title: NotRequired[str]
    explanation: NotRequired[str]
    next_step: NotRequired[str]
    status: NotRequired[int]
    provider: NotRequired[str]
    request_id: NotRequired[str]
    log_id: NotRequired[str]
    body: NotRequired[str]
    attempts: NotRequired[list[ContentBlockVariant9AttemptsItem]]


class ContentBlockVariant10(TypedDict):
    id: CommonNonBlankString
    type: Literal["attachment"]
    attachment_id: CommonNonBlankString
    name: CommonNonBlankString
    media_type: CommonNonBlankString


class ContentBlockVariant11(TypedDict):
    id: CommonNonBlankString
    type: Literal["notice"]
    code: CommonSnakeCaseId
    message: CommonNonBlankString


ContentBlock: TypeAlias = (
    ContentBlockVariant1
    | ContentBlockVariant2
    | ContentBlockVariant3
    | ContentBlockVariant4
    | ContentBlockVariant5
    | ContentBlockVariant6
    | ContentBlockVariant7
    | ContentBlockVariant8
    | ContentBlockVariant9
    | ContentBlockVariant10
    | ContentBlockVariant11
)


ContentContent: TypeAlias = list[ContentBlock]


class TurnTokens(TypedDict):
    """The tokens of all model calls of a turn."""

    cache_created: int
    cached: int
    input: int
    input_regular: int
    output: int
    reasoning: int
    total: NotRequired[int]


class TurnCost(TypedDict):
    """The price of a turn in USD. The parts are there only while the gateway that ran
    the turn still knows them.
    """

    total_cost: float
    provider: NotRequired[str]
    model: NotRequired[str]
    input_cost: NotRequired[float]
    input_uncached_cost: NotRequired[float]
    input_cached_cost: NotRequired[float]
    input_cache_write_cost: NotRequired[float]
    output_cost: NotRequired[float]


AttachmentAudience: TypeAlias = Literal["both", "user", "model"]


TranscriptionStatus: TypeAlias = Literal["silent", "unavailable"]


class TranscriptionSegment(TypedDict):
    """One line of the words in a recording, with its place in the recording."""

    start: float
    end: float
    text: str


class AttachmentOrigin(TypedDict):
    """Where a copied Council file came from. The sending client supplies it: a label,
    never proof of authorship.
    """

    author: str
    delivery: str
    version: int


class TurnAttachment(TypedDict):
    """A file of a turn. A large one leaves base64 out: read its bytes from the
    attachment route.
    """

    id: str
    source: Literal["user", "tool"]
    tool_call_id: str | None
    position: int
    kind: str
    media_type: str
    filename: str | None
    reference: str | None
    version: int
    audience: AttachmentAudience
    storage_uri: str | None
    size: int
    queued_turn_id: NotRequired[str]
    base64: NotRequired[str | None]
    transcription: str | None
    transcription_status: NotRequired[TranscriptionStatus]
    transcription_segments: list[TranscriptionSegment] | None
    duration_ms: NotRequired[int]
    peaks: NotRequired[list[float]]
    view_id: NotRequired[str]
    owner: NotRequired[ViewLiveOwner]
    origin: NotRequired[AttachmentOrigin]


TurnDelivery: TypeAlias = Literal["turn_end", "next_iteration"]


class AttachmentPreview(TypedDict):
    """A file of a message without its bytes, for a queue row or a chip."""

    filename: str
    media_type: str
    size: int
    size_label: str
    reference: NotRequired[str]
    path: NotRequired[str]


class QueuedTurnEditHold(TypedDict):
    """A client holds this queued turn in its editor. The row does not start while the
    hold is live, and the hold names its end, never the token that owns it.
    """

    expires_at: int


class ModelRoute(TypedDict):
    """The provider and the model of a call."""

    provider: str | None
    model: str | None


class TurnUtilization(TypedDict):
    """The context use after the last model call of a turn."""

    last_request_tokens: int
    turn_total_tokens: int
    model_input_limit: int
    auto_compress_above: NotRequired[int]
    saturation: int
    headroom_tokens: int
    prompt_cache: NotRequired[dict[str, JSONValue]]


class TurnRecord(TypedDict):
    """One turn of a session as the turn routes answer it."""

    turn_id: str
    session_id: str
    status: TurnStatus
    request: NotRequired[str | None]
    author: NotRequired[MessageAuthor]
    request_kind: RequestKind
    role: NotRequired[Literal["assistant"]]
    content: NotRequired[ContentContent]
    created_at: int
    position: NotRequired[int]
    completed_at: NotRequired[int | None]
    duration_ms: NotRequired[int]
    into_turn_id: NotRequired[str]
    iteration: NotRequired[int]
    sent_at: NotRequired[int]
    iteration_count: NotRequired[int]
    council: NotRequired[TurnCouncil | None]
    tokens: NotRequired[TurnTokens]
    cost: NotRequired[TurnCost]
    seq: NotRequired[int]
    display_request: NotRequired[str]
    error: NotRequired[str]
    attachments: NotRequired[list[TurnAttachment]]
    queued_at: NotRequired[int]
    started_at: NotRequired[int]
    cancelling_at: NotRequired[int]
    council_entry_id: NotRequired[int]
    deliver: NotRequired[TurnDelivery]
    idempotency_key: NotRequired[str]
    request_preview: NotRequired[str]
    attachment_previews: NotRequired[list[AttachmentPreview]]
    edit: NotRequired[QueuedTurnEditHold]
    event_start_seq: NotRequired[int]
    provider: NotRequired[str | None]
    model: NotRequired[str | None]
    llm_selected: NotRequired[ModelRoute | None]
    llm_actual: NotRequired[ModelRoute | None]
    is_llm_fallback: NotRequired[bool]
    llm_routing_trace: NotRequired[list[dict[str, JSONValue]] | None]
    is_needs_input: NotRequired[bool]
    tokens_per_second: NotRequired[float | None]
    utilization: NotRequired[TurnUtilization | None]


QueuePauseReason: TypeAlias = Literal["turn_failed", "turn_interrupted"]


class QueuePausedMarker(TypedDict):
    """The live hold of the turn queue: held turns wait for reason."""

    reason: QueuePauseReason
    held: int
    gen: NotRequired[int]
    at: NotRequired[int]


class SessionMatchHitsItem(TypedDict):
    turn_id: str
    turn_position: int
    part: NotRequired[str]
    side: Literal["request", "reply", "thinking"]
    snippet: str | None
    at: int
    request_kind: NotRequired[RequestKind]
    council: NotRequired[TurnCouncil]


class SessionMatch(TypedDict):
    """Why a search row matched the query. Only search rows carry it."""

    hits: list[SessionMatchHitsItem]
    rank: int
    is_in_title: bool
    is_in_request: bool
    is_in_reply: bool
    is_in_thinking: bool
    request_snippet: NotRequired[str | None]
    reply_snippet: NotRequired[str | None]


class SessionResume(TypedDict):
    cursor: int
    queued_turns: list[TurnRecord]
    queue_paused: None | QueuePausedMarker
    running_client_id: str | None
    root: str | None


class SessionAttachCursor(TypedDict):
    epoch: str
    cursor: int


class StepError(TypedDict):
    """Why a step failed."""

    message: NotRequired[str]
    type: NotRequired[str]
    data: NotRequired[dict[str, JSONValue]]


AgentsRole: TypeAlias = Literal["research", "implement", "verify"]


class AgentsAgentRunsItem(TypedDict):
    start: int
    end: int
    status: Literal["completed", "failed", "cancelled"]
    outcome: NotRequired[Literal["passed", "failed"]]


class AgentsAgent(TypedDict):
    id: NotRequired[str]
    session_id: str
    parent_id: str
    leader_id: str
    team_id: str
    task: str
    title: str
    role: NotRequired[AgentsRole]
    status: Literal[
        "waiting",
        "queued",
        "running",
        "completed",
        "failed",
        "cancelled",
        "blocked",
    ]
    after: NotRequired[list[str]]
    iterations_used: int
    provider: NotRequired[str]
    model: NotRequired[str]
    pending_input: NotRequired[bool]
    pending_input_count: NotRequired[int]
    question: NotRequired[str]
    question_entry_id: NotRequired[int]
    activity: NotRequired[str]
    note: NotRequired[str]
    result: NotRequired[str]
    outcome: NotRequired[Literal["passed", "failed"]]
    created_at: NotRequired[int]
    resumed_at: NotRequired[int | None]
    started_at: NotRequired[int]
    finished_at: NotRequired[int]
    inherited_turns: NotRequired[int]
    resumed_turns: NotRequired[int]
    turn_ids: NotRequired[list[str]]
    worked_ms: NotRequired[int]
    busy_started_at: NotRequired[int]
    elapsed_ms: NotRequired[int]
    runs: NotRequired[list[AgentsAgentRunsItem]]


class AgentsTeamClock(TypedDict):
    turn_id: str
    worked_ms: int
    busy_started_at: NotRequired[int]
    elapsed_ms: NotRequired[int]


StepStatus: TypeAlias = Literal["running", "done", "failed", "cancelled", "interrupted"]


class StepRevision(TypedDict):
    """The revision of one step, without its data."""

    id: str
    position: int
    revision: int
    status: StepStatus


class StepUserInputItem(TypedDict):
    queued_turn_id: str
    author: NotRequired[MessageAuthor]
    request: str
    display_request: NotRequired[str]
    attachment_previews: NotRequired[list[AttachmentPreview]]


class IterationAttachment(TypedDict):
    """A file that a tool call saved, without its bytes. Read them by iteration_id and
    index.
    """

    index: int
    attachment_id: str
    iteration_id: str
    tool_call_id: str | None
    kind: str
    media_type: str
    filename: str | None
    version: int
    audience: AttachmentAudience
    size: int
    storage: NotRequired[Literal["reference"]]
    path: NotRequired[str]
    transcription: NotRequired[str]
    transcription_status: NotRequired[TranscriptionStatus]
    transcription_segments: NotRequired[list[TranscriptionSegment]]
    duration_ms: NotRequired[int]
    peaks: NotRequired[list[float]]
    view_id: NotRequired[str]
    owner: NotRequired[ViewLiveOwner]


RuntimeBlockKind: TypeAlias = Literal["code"]


class SourceSpan(TypedDict):
    """A range of UTF-8 bytes in code, not in display_code. end is exclusive."""

    start: int
    end: int


class RuntimeOutsideCode(TypedDict):
    """The code that failed outside a block, with its neighbours. The block has only
    the call.
    """

    name: NotRequired[str]
    path: NotRequired[str]
    text: str
    start_line: int
    line: int


class FaultDetail(TypedDict):
    """Where a failed block failed: the place in its code, and the code outside it that
    this place called.
    """

    span: NotRequired[SourceSpan]
    outside: NotRequired[RuntimeOutsideCode]


ActivityState: TypeAlias = Literal[
    "idle",
    "running",
    "succeeded",
    "failed",
    "cancelled",
]


class ActivityCounts(TypedDict):
    running: int
    succeeded: int
    failed: int
    cancelled: int


ActivityPresenter: TypeAlias = Literal[
    "generic",
    "shell",
    "tests",
    "patch",
    "observation",
    "lint",
    "repl",
    "format",
    "list",
]


ActivitySignal: TypeAlias = Literal[
    "generic",
    "observation",
    "mutation",
    "verification",
    "external",
]


class ActivityResource(TypedDict):
    type: str
    id: str


class ActivityEvidenceVariant1(TypedDict):
    kind: Literal["arguments", "result", "error"]
    text: str


class ActivityDiffLine(TypedDict):
    kind: Literal["header", "hunk", "context", "addition", "deletion"]
    text: str
    is_redacted: NotRequired[Literal[True]]


class ActivityEvidenceVariant2(TypedDict):
    kind: Literal["diff"]
    text: str
    lines: list[ActivityDiffLine]
    additions: int
    deletions: int
    modifications: int
    is_truncated: bool
    is_redacted: bool


ActivityEvidence: TypeAlias = ActivityEvidenceVariant1 | ActivityEvidenceVariant2


ActivityTextFormat: TypeAlias = Literal["inline", "markdown"]


class ActivityFallback(TypedDict):
    """The headline and object when a row has no presentation. Old rows can omit this
    value.
    """

    headline: str
    object: NotRequired[str]


class ActivityContentVariantItem1(TypedDict):
    type: Literal["heading"]
    text: str


class ActivityContentVariantItem2(TypedDict):
    type: Literal["text"]
    text: str


class ActivityContentVariantItem3(TypedDict):
    type: Literal["markdown"]
    text: str


class ActivityContentVariantItem4(TypedDict):
    type: Literal["code"]
    text: str
    language: NotRequired[str]
    start_line: NotRequired[ViewCodeStartLine]
    marks: NotRequired[ViewCodeMarks]


class ActivityContentVariantItem5(TypedDict):
    type: Literal["tally"]
    segments: ViewTallySegments
    total: NotRequired[ViewTallyTotal]


class ActivityContentVariantItem6(TypedDict):
    type: Literal["compare"]
    rows: ViewCompareRows


class ActivityContentVariantItem7(TypedDict):
    type: Literal["steps"]
    steps: list[ViewStep]


class ActivityContentVariantItem8(TypedDict):
    type: Literal["badge"]
    badges: list[ViewBadgeItem]


class ActivityContentVariantItem9(TypedDict):
    type: Literal["diff"]
    text: str
    language: NotRequired[str]


class ActivityContentVariantItem10(TypedDict):
    type: Literal["table"]
    columns: list[str]
    rows: list[list[str]]
    paths: NotRequired[list[str]]


class ActivityContentVariantItem11(TypedDict):
    type: Literal["image"]
    attachment_id: str
    label: str


class ActivityContentVariantItem12(TypedDict):
    type: Literal["video"]
    attachment_id: str
    label: str


class ActivityContentVariantItem13(TypedDict):
    type: Literal["audio"]
    attachment_id: str
    label: str


class ActivityContentVariantItem14(TypedDict):
    type: Literal["file"]
    attachment_id: str
    label: str


class ActivityContentVariantItem15(TypedDict):
    type: Literal["progress"]
    label: str
    value: NotRequired[float]
    total: NotRequired[float]


class ActivityContentVariantItem16LinesItem(TypedDict):
    text: str
    stream: Literal["stdout", "stderr"]


class ActivityContentVariantItem16(TypedDict):
    type: Literal["terminal"]
    command: list[str]
    lines: list[ActivityContentVariantItem16LinesItem]
    omitted_lines: NotRequired[int]
    exit: NotRequired[int]


ActivityContent: TypeAlias = list[
    ActivityContentVariantItem1
    | ActivityContentVariantItem2
    | ActivityContentVariantItem3
    | ActivityContentVariantItem4
    | ActivityContentVariantItem5
    | ActivityContentVariantItem6
    | ActivityContentVariantItem7
    | ActivityContentVariantItem8
    | ActivityContentVariantItem9
    | ActivityContentVariantItem10
    | ActivityContentVariantItem11
    | ActivityContentVariantItem12
    | ActivityContentVariantItem13
    | ActivityContentVariantItem14
    | ActivityContentVariantItem15
    | ActivityContentVariantItem16
]


class ActivitySection(TypedDict):
    headline: str
    summary: str
    trail: NotRequired[list[str]]
    summary_format: NotRequired[ActivityTextFormat]
    content: ActivityContent


ActivityHandleId: TypeAlias = str


ActivityVerdict: TypeAlias = Literal["passed", "failed"]


class ActivityPresentation(TypedDict):
    headline: str
    summary: str
    summary_format: NotRequired[ActivityTextFormat]
    trail: NotRequired[list[str]]
    outcome: NotRequired[str]
    aside: NotRequired[str]
    content: ActivityContent
    sections: NotRequired[list[ActivitySection]]
    handle_id: NotRequired[ActivityHandleId]
    verdict: NotRequired[ActivityVerdict]


class ActivityRow2(TypedDict):
    id: str
    sequence: int
    operation: str
    presenter: ActivityPresenter
    signal: ActivitySignal
    state: ActivityState
    summary: str
    resources: list[ActivityResource]
    evidence: list[ActivityEvidence]
    argument_key: NotRequired[str]
    read_key: NotRequired[str]
    group_token: NotRequired[str]
    duration_ms: NotRequired[int]
    result_summary: NotRequired[str]
    error_summary: NotRequired[str]
    summary_format: NotRequired[ActivityTextFormat]
    result_format: NotRequired[ActivityTextFormat]
    is_truncated: NotRequired[Literal[True]]
    fallback: NotRequired[ActivityFallback]
    presentation: NotRequired[ActivityPresentation]
    handle_id: NotRequired[ActivityHandleId]


class ActivityRow1(TypedDict):
    id: str
    sequence: int
    operation: str
    presenter: ActivityPresenter
    signal: ActivitySignal
    state: ActivityState
    summary: str
    resources: list[ActivityResource]
    evidence: list[ActivityEvidence]
    argument_key: NotRequired[str]
    read_key: NotRequired[str]
    group_token: NotRequired[str]
    duration_ms: NotRequired[int]
    result_summary: NotRequired[str]
    error_summary: NotRequired[str]
    summary_format: NotRequired[ActivityTextFormat]
    result_format: NotRequired[ActivityTextFormat]
    is_truncated: NotRequired[Literal[True]]
    children: NotRequired[list[ActivityRow2]]
    fallback: NotRequired[ActivityFallback]
    presentation: NotRequired[ActivityPresentation]
    handle_id: NotRequired[ActivityHandleId]


class ActivityRow(TypedDict):
    id: str
    sequence: int
    operation: str
    presenter: ActivityPresenter
    signal: ActivitySignal
    state: ActivityState
    summary: str
    resources: list[ActivityResource]
    evidence: list[ActivityEvidence]
    argument_key: NotRequired[str]
    read_key: NotRequired[str]
    group_token: NotRequired[str]
    duration_ms: NotRequired[int]
    result_summary: NotRequired[str]
    error_summary: NotRequired[str]
    summary_format: NotRequired[ActivityTextFormat]
    result_format: NotRequired[ActivityTextFormat]
    is_truncated: NotRequired[Literal[True]]
    children: NotRequired[list[ActivityRow1]]
    fallback: NotRequired[ActivityFallback]
    presentation: NotRequired[ActivityPresentation]
    handle_id: NotRequired[ActivityHandleId]


class ActivityProjectionHistory(TypedDict):
    id: str
    revision: int
    total: int
    after: int
    next_after: int | None


class ActivityProjection(TypedDict):
    state: ActivityState
    counts: ActivityCounts
    rows: list[ActivityRow]
    history: NotRequired[ActivityProjectionHistory]


class StepBlock(TypedDict):
    """One tool call of a step, whole. Live events, attach and reads use this shape. A
    cancelled or interrupted block with neither started_at nor duration_ms never
    ran: show it as not run, without a timer.
    """

    id: str
    index: int
    status: StepStatus
    code: NotRequired[str | None]
    display_code: NotRequired[str]
    block_kind: NotRequired[RuntimeBlockKind]
    display_language: NotRequired[RuntimeDisplayLanguage]
    scope: NotRequired[str]
    started_at: NotRequired[int]
    op: NotRequired[str]
    render_segments: NotRequired[JSONValue]
    result_kind: NotRequired[str]
    result_detail: NotRequired[FaultDetail]
    tag: NotRequired[str]
    tool_call_id: NotRequired[str]
    llm_model: NotRequired[str]
    silent: NotRequired[bool]
    stdout: NotRequired[str]
    error: NotRequired[str]
    duration_ms: NotRequired[int]
    activity: NotRequired[ActivityProjection]


class TraceRun(TypedDict):
    """The run of a step. The gateway puts the steps of a turn into runs
    (contract/fixtures/trace-runs.json). A client puts adjacent steps with the same
    head together. A step without run is a run of its own.
    """

    head: int
    kind: Literal["steps", "error"]
    error: NotRequired[StepError]


class Step(TypedDict):
    """One step of a turn, whole. Live events, attach and reads use this shape. See
    docs/TRANSCRIPT.md.
    """

    id: str
    position: int
    revision: int
    status: StepStatus
    started_at: NotRequired[int]
    duration_ms: NotRequired[int]
    thinking: NotRequired[str]
    assistant_prose: NotRequired[str]
    presentation_content: NotRequired[ContentContent]
    user_input: NotRequired[list[StepUserInputItem]]
    attachments: NotRequired[list[IterationAttachment]]
    error: NotRequired[StepError]
    llm_model: NotRequired[str]
    blocks: list[StepBlock]
    run: NotRequired[TraceRun]


class TranscriptTurn(TypedDict):
    """One turn of a session with its steps. A turn that runs sends the steps that it
    has so far.
    """

    turn_id: str
    type: Literal["turn"]
    session_state_id: str
    position: int
    created_at: int
    status: Literal["running", "done", "error", "interrupted", "cancelled"]
    prior_outcome: NotRequired[str]
    request: str | None
    display_request: NotRequired[str]
    author: NotRequired[MessageAuthor]
    request_kind: RequestKind
    council: NotRequired[TurnCouncil]
    content: ContentContent
    error: NotRequired[str | StepError]
    attachments: NotRequired[list[TurnAttachment]]
    agents: NotRequired[list[AgentsAgent]]
    team_clock: NotRequired[AgentsTeamClock]
    revisions: list[StepRevision]
    steps: list[Step]
    iteration_count: int
    duration_ms: int
    input_tokens: int
    input_regular_tokens: int
    input_cache_write_tokens: int
    input_cache_read_tokens: int
    output_tokens: int
    output_reasoning_tokens: int
    total_cost: float
    provider: NotRequired[str]
    model: NotRequired[str]
    llm_selected: ModelRoute | None
    llm_actual: ModelRoute | None
    is_llm_fallback: bool
    llm_routing_trace: list[dict[str, JSONValue]] | None
    tokens_per_second: NotRequired[float]
    meta_summary: NotRequired[str]
    meta_fallback_note: NotRequired[str]


class TranscriptRecord(TypedDict):
    turns: list[TranscriptTurn]
    total: int
    offset: int
    has_more: bool


class ViewRequests(TypedDict):
    requests: list[dict[str, JSONValue]]


class SessionModelPairVariant2(TypedDict):
    provider: str
    model: str
    account: NotRequired[str]


SessionModelPair: TypeAlias = None | SessionModelPairVariant2


class SessionModelRecord(TypedDict):
    model: SessionModelPair
    default: SessionModelPair


SettingSource: TypeAlias = Literal["default", "global", "project", "group", "session"]


class SettingLevel(TypedDict):
    """One scope on the way from the machine to the target of the settings."""

    scope: ToggleScope
    target_id: NotRequired[str]
    label: NotRequired[str]


SettingValue: TypeAlias = bool | str | float | list[JSONValue] | dict[str, JSONValue]


class SettingOverriddenBy(TypedDict):
    scope: ToggleScope
    enabled: NotRequired[bool]
    value: NotRequired[SettingValue]


class PresetsEntry(TypedDict):
    id: str
    label: str
    description: NotRequired[str]


class PresetsOptions(TypedDict):
    """The editor options of a presets row. A preset gives one value to each slot."""

    slots: list[PresetsEntry]
    builtin: list[PresetsEntry]
    is_previewable: NotRequired[bool]
    max_custom: NotRequired[int]


class Setting(TypedDict):
    id: str
    label: str
    description: NotRequired[str]
    type: Literal["boolean", "enum", "string", "number", "array", "object"]
    scopes: NotRequired[list[ToggleScope]]
    scope: NotRequired[ToggleScope]
    source: NotRequired[SettingSource]
    is_override: NotRequired[bool]
    decided_in: NotRequired[SettingLevel]
    overridden_by: NotRequired[SettingOverriddenBy]
    enabled: NotRequired[bool]
    value: NotRequired[SettingValue]
    choices: NotRequired[list[str]]
    is_experimental: NotRequired[bool]
    multiline: NotRequired[bool]
    editor: NotRequired[
        Literal[
            "switch",
            "select",
            "text",
            "secret",
            "multiline",
            "number",
            "paths",
            "filesystem",
            "network",
            "list",
            "presets",
            "models",
        ]
    ]
    is_set: NotRequired[bool]
    schema: NotRequired[str]
    applies: NotRequired[
        Literal["immediate", "next_call", "next_turn", "reload", "restart"]
    ]
    own_value: NotRequired[JSONValue]
    inherited_value: NotRequired[SettingValue]
    inherited_source: NotRequired[SettingSource]
    max_length: NotRequired[int]
    is_optional: NotRequired[bool]
    lock_reason: NotRequired[str]
    inheritance: NotRequired[Literal["override", "restrict"]]
    choice_labels: NotRequired[dict[str, str]]
    change_error: NotRequired[str]
    parent: NotRequired[str]
    children: NotRequired[list[Setting]]
    editor_options: NotRequired[PresetsOptions]


class SessionResponseControls(TypedDict):
    """Response settings and selected model capabilities on creation with
    include=model.
    """

    settings: dict[str, Setting]
    detail: dict[str, JSONValue] | None


class SessionSlashesCommandsItem(TypedDict):
    name: str
    doc: str
    saveable: NotRequired[bool]


class SessionSlashes(TypedDict):
    commands: list[SessionSlashesCommandsItem]


class KeybindingVariant1(TypedDict):
    """One TUI key binding that an extension declares: the key after C-x runs a slash
    command, a built-in TUI verb or an extension function.
    """

    key: str
    command: str
    label: str
    group: NotRequired[str]
    extension: NotRequired[str]


class KeybindingVariant2(TypedDict):
    """One TUI key binding that an extension declares: the key after C-x runs a slash
    command, a built-in TUI verb or an extension function.
    """

    key: str
    action: str
    label: NotRequired[str]
    group: NotRequired[str]
    extension: NotRequired[str]


class KeybindingVariant3(TypedDict):
    """One TUI key binding that an extension declares: the key after C-x runs a slash
    command, a built-in TUI verb or an extension function.
    """

    key: str
    run: Literal[True]
    label: str
    group: NotRequired[str]
    extension: NotRequired[str]


Keybinding: TypeAlias = KeybindingVariant1 | KeybindingVariant2 | KeybindingVariant3


class KeybindingList(TypedDict):
    """The TUI key bindings of the extensions of one session, in extension order, then
    declaration order.
    """

    keybindings: list[Keybinding]


class SessionRecord(TypedDict):
    """The wire soul of one session: its stored record and its live gateway status.
    goal is null until an explicit /goal or SDK request creates it. List rows also
    carry unread_answers and is_unread. Search rows also carry match. GET with
    include=queued adds queued_turns and queue_paused.
    """

    runtime_id: NotRequired[RuntimeRuntimeId]
    id: str
    channel: str
    agent_name: str
    title: str | None
    goal: None | SessionGoal
    model: str | None
    created_at: int
    project_id: str | None
    project_name: str | None
    project_position: int
    space_ids: list[str]
    favorite_rank: float | None
    archived_at: int | None
    origin: SessionOrigin
    status: Literal["idle", "running", "suspended"]
    live: bool
    is_awaiting_input: bool
    awaiting_input_count: int
    current_turn_id: str | None
    turn_count: int
    answer_count: int
    was_interrupted: bool
    was_failed: bool
    team: SessionTeam
    agent: SessionAgent
    server_time_ms: int
    model_pref: NotRequired[None | AgentsModelPair]
    modified_at: NotRequired[int]
    running_request: NotRequired[str]
    running_request_kind: NotRequired[RequestKind]
    running_council: NotRequired[TurnCouncil | None]
    running_started_at: NotRequired[int]
    running_position: NotRequired[int]
    running_created_at: NotRequired[int]
    queued_turns: NotRequired[list[TurnRecord]]
    queue_paused: NotRequired[None | QueuePausedMarker]
    unread_answers: NotRequired[int]
    is_unread: NotRequired[bool]
    match: NotRequired[SessionMatch]
    resume: NotRequired[SessionResume]
    root: NotRequired[str]
    attach: NotRequired[SessionAttachCursor]
    transcript: NotRequired[TranscriptRecord]
    live_views: NotRequired[AppList]
    input_views: NotRequired[ViewRequests]
    model_settings: NotRequired[SessionModelRecord]
    response_controls: NotRequired[SessionResponseControls]
    slashes: NotRequired[SessionSlashes]
    keybindings: NotRequired[KeybindingList]
    external_id: NotRequired[str | None]


class SessionRead(TypedDict):
    session_id: str
    reader: str
    seen_answers: int
    is_unread: bool


class ProjectOverviewProjectsItem(TypedDict):
    awaiting_count: int
    last_activity_ms: int
    live_count: int
    name: str
    project_id: str | None
    root: str
    session_count: int
    stopped_count: int
    unread_count: int


class ProjectOverview(TypedDict):
    project_count: int
    session_count: int
    live_count: int
    awaiting_count: int
    unread_count: int
    stopped_count: int
    projects: list[ProjectOverviewProjectsItem]
    server_time_ms: int


ProviderAuthKind: TypeAlias = Literal["api-key", "none", "oauth"]


class ProviderPreset(TypedDict):
    """One provider that this gateway knows and that the fleet does not have."""

    id: str
    label: str
    auth_kind: ProviderAuthKind
    is_local: bool
    models: list[str]
    base_url: str
    api_style: NotRequired[
        Literal["anthropic", "cloud-code", "gemini", "openai-compatible-responses"]
    ]


class ProviderPresets(TypedDict):
    presets: list[ProviderPreset]


class RouterModel(TypedDict):
    """What a picker needs to offer the options of one model."""

    name: str
    recording_inputs: NotRequired[list[Literal["audio", "video"]]]
    is_reasoning_effort_configurable: bool
    reasoning_effort_options: list[str]
    verbosity_style: Literal["openai-text"] | None
    thinking_display_style: Literal["anthropic-display"] | None
    modalities: ProviderModelModalities


class ProviderStatusStatus(TypedDict):
    auth_state: Literal["degraded", "rejected", "signed_out", "unverified", "verified"]
    is_authenticated: bool
    error: NotRequired[str]
    detail: NotRequired[str]
    console: NotRequired[Literal["linked", "available"]]


ProviderAccountId: TypeAlias = str


class ProviderAccount(TypedDict):
    """One account of a provider. Accounts have a fixed order, primary first; the
    gateway router picks among them, clients never do.
    """

    account: ProviderAccountId
    label: str
    provider_account: str | None
    is_primary: bool
    status: ProviderStatusStatus
    limits: NotRequired[None | ProviderReport]


class RouterProvider(TypedDict):
    """One provider of the fleet, with its sign-in and its limits."""

    id: str
    label: str
    is_managed: bool
    auth_kind: ProviderAuthKind | Literal["managed"]
    base_url: str | None
    models: list[str]
    model_details: list[RouterModel]
    is_default: bool
    default_model: str | None
    is_fallback: bool
    fallback_model: str | None
    reasoning_level: str | None
    reasoning_effort: str | None
    status: ProviderStatusStatus
    limits: ProviderReport
    accounts: NotRequired[list[ProviderAccount]]


class RouterFleet(TypedDict):
    """The provider fleet. A provider removal also gives is_removed."""

    providers: list[RouterProvider]
    is_removed: NotRequired[bool]


class ProviderAuthVariant1FieldsItem(TypedDict):
    id: str
    label: str
    secret: bool
    optional: bool


class ProviderAuthVariant1(TypedDict):
    """The flow that `auth/start` starts. `kind` is pkce, device or api-key."""

    flow_id: str
    provider_id: str
    kind: Literal["pkce", "device", "api-key"]
    expires_at: int
    url: NotRequired[str]
    redirect_uri: NotRequired[str]
    callback_mode: NotRequired[Literal["app", "loopback", "manual"]]
    purpose: NotRequired[Literal["console"]]
    user_code: NotRequired[str]
    verification_uri: NotRequired[str]
    interval_ms: NotRequired[int]
    instructions: NotRequired[list[str] | None]
    fields: NotRequired[list[ProviderAuthVariant1FieldsItem]]


class ProviderAuthVariant2(TypedDict):
    """The status of a sign-in step, with the poll message and the sign-in lines.
    `confirm-account` means the sign-in has only a workspace or organization id, and
    another account already has it: `account` and `label` name that account. The
    person answers with `confirm` on `auth/complete`; nothing is saved before.
    """

    status: Literal[
        "pending",
        "ok",
        "error",
        "confirm-account",
        "cancelled",
        "logged-out",
        "not-authenticated",
    ]
    account: NotRequired[str]
    label: NotRequired[str]
    message: NotRequired[str | None]
    instructions: NotRequired[list[str] | None]


ProviderAuth: TypeAlias = ProviderAuthVariant1 | ProviderAuthVariant2


class ProviderLimits(TypedDict):
    report: ProviderReport


class ProviderStatus(TypedDict):
    status: ProviderStatusStatus


class ProviderResetOutcome(TypedDict):
    outcome: Literal["reset", "nothing_to_reset", "no_credit", "already_redeemed"]


class Proxy(TypedDict):
    """The forward proxy of the gateway. A client sends a request for a matching host
    to `port` on the host of the gateway, with the gateway token as the user name of
    `Proxy-Authorization: Basic`.
    """

    is_enabled: bool
    port: int | None
    allowed_domains: list[str]
    denied_domains: list[str]
    ports: list[int]


class SessionShelfRest(TypedDict):
    """The sessions of one Space that a session list with `shelf_limit` does not send.
    An archived session counts only in `sessions`.
    """

    space_id: str
    sessions: int
    live: int
    awaiting: int
    unread: int
    stopped: int


class SessionList(TypedDict):
    order: NotRequired[Literal["recent", "created", "name"]]
    sessions: list[SessionRecord]
    spaces: NotRequired[list[SpaceRecord]]
    space_page: NotRequired[SpacePage]
    space_sessions: NotRequired[list[SessionRecord] | None]
    space_sessions_rest: NotRequired[list[SessionShelfRest]]
    total: NotRequired[int]
    limit: NotRequired[int | None]
    has_more: NotRequired[bool]
    next_cursor: NotRequired[str | None]


class SessionCreatedMinimal(TypedDict):
    """The new session id and creation metadata, when no sections are requested."""

    runtime_id: NotRequired[RuntimeRuntimeId]
    id: str
    channel: str
    title: str | None
    goal: None | SessionGoal
    external_id: str | None
    space_ids: list[str]
    origin: SessionOrigin
    project_id: NotRequired[str | None]


SessionCreated: TypeAlias = SessionCreatedMinimal | SessionRecord


ActivityPage: TypeAlias = dict[str, JSONValue]


class SessionArtifactRow(TypedDict):
    """One file of a session with the turn that made it."""

    index: int
    attachment_id: str
    iteration_id: str
    tool_call_id: str | None
    kind: str
    media_type: str
    filename: str | None
    version: int
    audience: AttachmentAudience
    size: int
    storage: NotRequired[Literal["reference"]]
    path: NotRequired[str]
    transcription: NotRequired[str]
    transcription_status: NotRequired[TranscriptionStatus]
    transcription_segments: NotRequired[list[TranscriptionSegment]]
    duration_ms: NotRequired[int]
    peaks: NotRequired[list[float]]
    view_id: NotRequired[str]
    owner: NotRequired[ViewLiveOwner]
    turn: int
    turn_id: str


class SessionArtifacts(TypedDict):
    artifacts: list[SessionArtifactRow]


class Upload(TypedDict):
    upload_id: str
    size: int


class SessionBlock(TypedDict):
    """The result of one block: the text that the agent sees. `is_error` is true when
    the block failed.
    """

    result: str
    is_error: bool


class TurnCancelSuccess(TypedDict):
    status: Literal["cancelling", "deleted"]
    turn_id: NotRequired[str]
    also_cancelled: NotRequired[list[str]]


class TurnCancelRefusal(TypedDict):
    accepted: Literal[False]
    reason: Literal["no_running_turn", "not_running"]
    turn_id: NotRequired[str]
    turn_status: NotRequired[str]


TurnCancel: TypeAlias = TurnCancelSuccess | TurnCancelRefusal


SessionContext: TypeAlias = dict[str, JSONValue]


class SessionPromptRuntime(TypedDict):
    id: str
    display_name: str
    tool_name: str


class SessionPromptPart(TypedDict):
    chars: int
    lines: int
    tokens: int
    digest: str
    id: str
    owner: str
    label: str
    content: str
    path: NotRequired[str]
    audience: NotRequired[SessionRole]


class SessionPromptMessagesItem(TypedDict):
    chars: int
    lines: int
    tokens: int
    digest: str
    tag: str
    role: str
    parts: list[SessionPromptPart]


PromptTokenSource: TypeAlias = Literal["provider", "estimate"]


class SessionPrompt(TypedDict):
    """The stable system messages of one session, part by part."""

    chars: int
    lines: int
    tokens: int
    digest: str
    runtime: SessionPromptRuntime
    runtimes: list[str]
    audience: SessionRole
    interactive: bool
    messages: list[SessionPromptMessagesItem]
    token_source: PromptTokenSource


PromptAuditVerdict: TypeAlias = Literal["keep", "rewrite", "move", "question"]


class PromptAuditOwner(TypedDict):
    owner: str
    tokens: int


class PromptAuditPart(TypedDict):
    """One part of one variant. `key` is `owner | label`, and `status` compares the
    text with the audited baseline.
    """

    key: str
    message: str
    owner: str
    label: str
    tokens: int
    chars: int
    digest: str
    content: str
    status: Literal["new", "changed", "same"]
    path: NotRequired[str]
    audience: NotRequired[SessionRole]


class PromptAuditVariant(TypedDict):
    """One system prompt: a runtime, a role and the interactive flag."""

    variant: str
    runtime: str
    audience: SessionRole
    interactive: bool
    tokens: int
    chars: int
    digest: str
    token_source: PromptTokenSource
    baseline_at: int | None
    by_owner: list[PromptAuditOwner]
    parts: list[PromptAuditPart]
    removed: list[str]


class PromptAuditDecision(TypedDict):
    """One decision about one part. `digest` is the text that it is about; a decision
    is `stale` once that text changes.
    """

    id: str
    at: int
    by: Literal["human", "agent"]
    key: str
    variant: str
    digest: str
    verdict: PromptAuditVerdict
    note: str
    resolved: str | None
    stale: bool


class PromptAuditAuditor(TypedDict):
    session_id: str


class PromptAudit(TypedDict):
    """The system prompt of each variant, part by part, against the audited baseline,
    with the decisions of the ledger in `.vis/prompt-audit`.
    """

    root: str
    verdicts: list[PromptAuditVerdict]
    variants: list[PromptAuditVariant]
    decisions: list[PromptAuditDecision]
    open: int
    auditor: PromptAuditAuditor | None


class PromptAuditAccept(TypedDict):
    variants: list[str]


class PromptAuditSend(TypedDict):
    turn_id: str


class SessionHistory(TypedDict):
    """The index of a session, or the matches of `search`. Long texts are handles; read
    them with `GET /v1/sessions/:sid/history/text`.
    """

    session: NotRequired[dict[str, JSONValue]]
    turns: NotRequired[list[dict[str, JSONValue]]]
    words: NotRequired[list[str]]
    matched_words: NotRequired[int]
    turns_scanned: NotRequired[int]
    count: NotRequired[int]
    matches: NotRequired[list[dict[str, JSONValue]]]


class HistoryText(TypedDict):
    """One part of a text handle."""

    text: str
    next: int | None


class CouncilBinding(TypedDict):
    space_ids: list[str]
    activation_id: str | None


AgentSpawned: TypeAlias = AgentsAgent


class AgentsRecordMessagesItem(TypedDict):
    entry_id: int
    content: str


class AgentsRecordError(TypedDict):
    """Why a failed child stopped. Code rate_limited means a 429 from its provider.
    Code provider_failed means another provider failure. Code not_started means that
    its turn never started. Code interrupted means that its turn stopped before its
    end. Code dependency_failed means that a task in after did not complete, so a
    blocked child never started. Code turn_failed means that its turn ended with an
    error, for example an engine fault; message gives that error.
    """

    code: Literal[
        "rate_limited",
        "provider_failed",
        "not_started",
        "interrupted",
        "dependency_failed",
        "turn_failed",
    ]
    message: str


class AgentsRecord(TypedDict):
    session_id: str
    id: NotRequired[str | None]
    status: Literal[
        "waiting",
        "queued",
        "running",
        "asking",
        "completed",
        "failed",
        "cancelled",
        "blocked",
    ]
    after: NotRequired[list[str] | None]
    result: NotRequired[str | None]
    outcome: NotRequired[Literal["passed", "failed"] | None]
    answer: NotRequired[str | None]
    question: NotRequired[str | None]
    question_entry_id: NotRequired[int | None]
    iterations_used: NotRequired[int | None]
    notes: NotRequired[list[str] | None]
    messages: NotRequired[list[AgentsRecordMessagesItem] | None]
    step_ms: NotRequired[int | None]
    elapsed_ms: NotRequired[int | None]
    alerts: NotRequired[list[Literal["slow_step", "errors", "awaits_person"]] | None]
    warning: NotRequired[str | None]
    error: NotRequired[AgentsRecordError | None]


AgentsRecords: TypeAlias = list[AgentsRecord]


AgentRecords: TypeAlias = AgentsRecords


class AgentsSubagentTask(TypedDict):
    id: str
    session_id: str


AgentsSubagentTasks: TypeAlias = list[AgentsSubagentTask]


SubagentTasks: TypeAlias = AgentsSubagentTasks


TaskKind: TypeAlias = Literal["tool", "shell", "mcp", "subagent"]


TaskState: TypeAlias = Literal["running", "done", "failed", "cancelled"]


class TaskOrigin(TypedDict):
    turn: NotRequired[int | None]
    iteration: NotRequired[int | None]
    extension: NotRequired[str]
    block: NotRequired[str]


class Task(TypedDict):
    id: str
    session_id: str
    kind: TaskKind
    name: str
    label: NotRequired[str]
    state: TaskState
    origin: TaskOrigin
    started_at: int
    ended_at: NotRequired[int]
    cancel_reason: NotRequired[
        Literal[
            "agent",
            "person",
            "turn",
            "reload",
            "session_close",
            "worker_death",
            "owner_ended",
        ]
    ]
    error: NotRequired[str]
    view_ids: list[str]
    detached: bool


class TaskList(TypedDict):
    tasks: list[Task]


class CouncilReadinessPingsItem(TypedDict):
    entry_id: CouncilEntryId
    author_session_id: str
    created_at: int


class CouncilReadinessRequestsItem(TypedDict):
    session_id: str
    entry_id: CouncilEntryId


class CouncilReadiness(TypedDict):
    cursor: str
    pings: list[CouncilReadinessPingsItem]
    requests: list[CouncilReadinessRequestsItem]


class TaskStatus(TypedDict):
    task: Task
    value: NotRequired[CouncilReadiness]
    record: NotRequired[AgentsRecord]


class TaskLog(TypedDict):
    lines: list[str] | None


class TaskCancel(TypedDict):
    requested: bool
    reason: NotRequired[Literal["already_ended", "already_requested"]]


class TaskAcknowledgement(TypedDict):
    acknowledged: bool


class AgentsTimelineItemsItem(TypedDict):
    at: int
    kind: Literal["started", "continued", "note", "message", "finished"]
    text: NotRequired[str]
    status: NotRequired[
        Literal[
            "waiting",
            "queued",
            "running",
            "completed",
            "failed",
            "cancelled",
            "blocked",
        ]
    ]
    outcome: NotRequired[Literal["passed", "failed"]]


class AgentsTimeline(TypedDict):
    session_id: str
    items: list[AgentsTimelineItemsItem]


AgentTimeline: TypeAlias = AgentsTimeline


class SessionAlert(TypedDict):
    title: str
    body: str


CouncilSource: TypeAlias = Literal["host", "sdk"]


class CouncilSourceRefScope(TypedDict):
    turn: int
    iter: int
    next_form: int


class CouncilSourceRef(TypedDict):
    session_id: str
    scope: CouncilSourceRefScope | None
    operation_id: NotRequired[str]
    session_state_id: NotRequired[str]
    session_turn_soul_id: NotRequired[str]
    session_turn_state_id: NotRequired[str]
    session_turn_iteration_id: NotRequired[str]
    tool_call_id: NotRequired[str]


class CouncilReplyState(TypedDict):
    session_id: str
    state: Literal["pending", "delivered", "replied", "unavailable", "interrupted"]
    reply_entry_id: NotRequired[CouncilEntryId]
    delivered_turn_id: NotRequired[str]
    delivered_at: NotRequired[int]


class CouncilEntryTaskVariant1(TypedDict):
    """A task of a publish result. A client gets the session of the child. A session
    block gets the token of a Task handle.
    """

    id: str
    session_id: str


class CouncilEntryTaskVariant2(TypedDict):
    """A task of a publish result. A client gets the session of the child. A session
    block gets the token of a Task handle.
    """

    id: str
    token: str


CouncilEntryTask: TypeAlias = CouncilEntryTaskVariant1 | CouncilEntryTaskVariant2


class CouncilEntryRecord(TypedDict):
    thread_id: CouncilEntryId
    space_id: str | None
    content: str
    author_session_id: str
    created_at: int
    source: CouncilSource
    ping: list[str]
    title: NotRequired[str]
    source_ref: NotRequired[CouncilSourceRef]
    reply_required: NotRequired[bool]
    reply_to: NotRequired[CouncilEntryId]
    replies: NotRequired[list[CouncilReplyState]]
    entry_id: CouncilEntryId
    tasks: NotRequired[list[CouncilEntryTask]]


CouncilCursor: TypeAlias = int


_Row = TypeVar("_Row")


class CursorPage(TypedDict, Generic[_Row]):
    entries: list[_Row]
    after: CouncilCursor
    has_more: bool


CouncilEntryPage: TypeAlias = CursorPage[CouncilEntryRecord]


class CouncilMemberRecord(TypedDict):
    session_id: str
    title: str
    state: Literal["running", "queued", "held"]


CouncilMembers: TypeAlias = list[CouncilMemberRecord]


class CouncilThreadRecord(TypedDict):
    thread_id: CouncilEntryId
    title: str
    author_session_id: str
    created_at: int


CouncilThreadPage: TypeAlias = CursorPage[CouncilThreadRecord]


class CouncilWatchTask(TypedDict):
    id: str
    kind: Literal["tool"]
    name: str
    value: NotRequired[CouncilReadiness]


class TurnQueueStep(TypedDict):
    turn: TurnRecord | None


SessionEventType: TypeAlias = Literal[
    "block.updated",
    "context.updated",
    "event.elided",
    "extensions.reloaded",
    "notification",
    "provider.limits_changed",
    "queue.paused",
    "queue.resumed",
    "secrets.stored",
    "session.agent_name_updated",
    "session.attached",
    "session.created",
    "session.deleted",
    "session.detail",
    "session.goal_updated",
    "session.model_updated",
    "session.prompt_suggested",
    "session.status",
    "session.team_updated",
    "session.title_updated",
    "settings.changed",
    "speech.committed",
    "speech.invalidated",
    "step.text",
    "step.updated",
    "stream.ready",
    "subscription.ready",
    "task.ended",
    "task.started",
    "task.updated",
    "turn.attachment_updated",
    "turn.cancelled",
    "turn.completed",
    "turn.failed",
    "turn.interrupted",
    "turn.progress",
    "turn.queued",
    "turn.queued.deleted",
    "turn.queued.drained",
    "turn.queued.moved",
    "turn.queued.sent",
    "turn.queued.updated",
    "turn.started",
    "view.close",
    "view.open",
    "view.patch",
    "voice.admission",
    "voice.input_overflow",
    "voice.playback",
    "voice.speech",
    "voice.utterance",
]


class SessionEvent(TypedDict):
    schema: Literal[1]
    seq: int
    ts: int
    session_id: str
    type: SessionEventType


class TaskBaseline(TypedDict):
    """The payload of subscription.ready: the fields after type and session_id."""

    audit_after_ms: NotRequired[Literal[300000]]
    cursor: int
    current_turn_id: str | None
    is_live: bool
    server_time_ms: int
    goal: None | SessionGoal
    tasks: list[Task]
    tasks_seq: int
    type: Literal["subscription.ready"]
    session_id: str


class SessionEvents(TypedDict):
    cursor: NotRequired[int]
    events: list[SessionEvent | TaskBaseline]


class SessionForkTurnsTurnsItem(TypedDict):
    turn_id: str
    request: NotRequired[str | None]
    request_kind: NotRequired[RequestKind]
    council: NotRequired[TurnCouncil | None]
    status: TurnStatus
    created_at: int
    answer: NotRequired[str | None]
    is_forked: NotRequired[bool]


class SessionForkTurns(TypedDict):
    turns: list[SessionForkTurnsTurnsItem]


class SessionWrapped(TypedDict):
    session: SessionRecord


class SessionFsOpen(TypedDict):
    path: str
    is_open: bool


FileOpenerId: TypeAlias = str


class FileOpenersOpenersItem(TypedDict):
    id: FileOpenerId
    label: str


class FileOpeners(TypedDict):
    """The apps of the gateway host that can open a file, file manager first."""

    openers: list[FileOpenersOpenersItem]


class FilePreviewVariant1(TypedDict):
    """One window of clipped lines around the line that the client named."""

    path: str
    kind: Literal["text"]
    line: int
    first_line: int
    lines: list[str]
    is_truncated: bool
    size_bytes: int


PreviewImageBytes: TypeAlias = int


class FilePreviewVariant2(TypedDict):
    """A picture that a browser draws, typed by its first bytes, not by its file name."""

    path: str
    kind: Literal["image"]
    media_type: Literal[
        "image/png",
        "image/jpeg",
        "image/gif",
        "image/webp",
        "image/avif",
    ]
    size_bytes: PreviewImageBytes
    data: str


class FilePreviewVariant3(TypedDict):
    """Another file with a NUL byte. The gateway does not read it."""

    path: str
    kind: Literal["binary"]
    size_bytes: int


class FilePreviewVariant4(TypedDict):
    """A recording or a clip that a browser plays, typed by its first bytes. A player
    reads it from content_url, which streams the file and answers Range requests.
    """

    path: str
    kind: Literal["media"]
    media_type: str
    size_bytes: int
    content_url: str
    expires_at: int


FilePreview: TypeAlias = (
    FilePreviewVariant1
    | FilePreviewVariant2
    | FilePreviewVariant3
    | FilePreviewVariant4
)


class AttachmentLink(TypedDict):
    """The answer of GET /v1/sessions/:sid/iterations/:iid/attachments/:idx/link for an
    attachment that keeps a reference to a file on the gateway machine. A frame, a
    download link or another app cannot send the gateway token, so they open
    content_url. The route answers 409 attachment-not-reference for an attachment
    that has its bytes in the session database, 404 attachment-not-found for an
    unknown attachment and 404 attachment-file-missing when the file is gone.
    """

    content_url: str
    expires_at: int


class AgentNote(TypedDict):
    """The page note that the model sees, or null when the note is blank."""

    id: str
    agent_note: str | None


class VisualizationStateEditsItem1(TypedDict):
    variant: int


class VisualizationStateEditsItem2(TypedDict):
    variant: int
    path: str
    label: str
    comment: str


class VisualizationStateEditsItem3(TypedDict):
    group: int
    field: int
    value: bool | float | str


class VisualizationState(TypedDict):
    edits: NotRequired[
        list[
            VisualizationStateEditsItem1
            | VisualizationStateEditsItem2
            | VisualizationStateEditsItem3
        ]
    ]


class QueueSendNowSkippedItem(TypedDict):
    turn_id: str
    reason: Literal["not_steerable", "held_by_cancel", "held_by_edit"]


class QueueSendNow(TypedDict):
    marked: list[str]
    skipped: list[QueueSendNowSkippedItem]


class SessionGoals(TypedDict):
    goals: list[SessionGoal]


class RunningProcessesProcessesItem(TypedDict):
    session_id: str
    id: str
    label: str
    pid: int
    is_tty: bool
    cpu_percent: float | None
    rss_bytes: int | None


class RunningProcessesGateway(TypedDict):
    pid: int | None
    cpu_percent: float | None
    rss_bytes: int | None


class RunningProcessesOther(TypedDict):
    cpu_percent: float | None
    rss_bytes: int | None


class RunningProcesses(TypedDict):
    processes: list[RunningProcessesProcessesItem]
    partial: bool
    host_memory_bytes: int | None
    host_used_bytes: int | None
    host_cpu_count: int | None
    host_cpu_percent: float | None
    host_swap_bytes: int | None
    host_swap_used_bytes: int | None
    gateway: RunningProcessesGateway
    other: RunningProcessesOther


class SessionResources(TypedDict):
    resources: list[dict[str, JSONValue]]


class SessionResourceStop(TypedDict):
    result: str
    id: NotRequired[str]
    message: NotRequired[str]


class ReviewSnapshotFilesItem(TypedDict):
    path: str
    added: int
    removed: int
    diff: str
    before_url: NotRequired[str]
    after_url: NotRequired[str]
    preview_note: NotRequired[str]


class ReviewSnapshotCheckpointsItem(TypedDict):
    id: str
    label: str


class ReviewSnapshotGit(TypedDict):
    branch: str
    ahead: int
    behind: int


class ReviewThread(TypedDict):
    path: str
    line: int
    body: str


class ReviewSnapshot(TypedDict):
    revision: str
    files: list[ReviewSnapshotFilesItem]
    checkpoints: list[ReviewSnapshotCheckpointsItem]
    git: NotRequired[ReviewSnapshotGit]
    findings: NotRequired[list[ReviewThread]]
    summary: NotRequired[str]
    log: NotRequired[list[str]]
    message: NotRequired[str]


class KeybindingRunResult(TypedDict):
    """The result of one run binding. The function returns it, or the gateway reports
    its failure.
    """

    status: Literal["ok", "error"]
    title: NotRequired[str]
    body: NotRequired[str]


class SessionAppLaunchersAppsItem(TypedDict):
    extension: str
    key: str
    title: str
    icon: str | None
    view_id: str | None


class SessionAppLaunchers(TypedDict):
    apps: list[SessionAppLaunchersAppsItem]


class SessionAppLaunched(TypedDict):
    view_id: str


class SessionAtifAgent(TypedDict):
    name: str
    version: str
    model_name: NotRequired[str]


class SessionAtifStepsItem(TypedDict):
    step_id: int
    source: Literal["user", "agent", "system"]
    message: str


class SessionAtifFinalMetrics(TypedDict):
    total_steps: int
    total_prompt_tokens: NotRequired[int]
    total_completion_tokens: NotRequired[int]
    total_cached_tokens: NotRequired[int]
    total_cost_usd: NotRequired[float]


class SessionAtif(TypedDict):
    """An ATIF v1.8 trajectory from Vis."""

    schema_version: Literal["ATIF-v1.8"]
    session_id: str
    trajectory_id: str
    agent: SessionAtifAgent
    steps: list[SessionAtifStepsItem]
    final_metrics: SessionAtifFinalMetrics
    subagent_trajectories: NotRequired[list[SessionAtif]]


class VoiceJobSpeechSpansItem(TypedDict):
    start_ms: int
    end_ms: int


class VoiceJobAudio(TypedDict):
    """The audio of a synthesis. Read it with the audio route of the job."""

    media_type: str
    bytes: int
    sample_rate: NotRequired[int]


class VoiceJobFallback(TypedDict):
    """The local engine that did the work after the provider failed."""

    engine: str
    error: str


class VoiceJob(TypedDict):
    """One transcription or synthesis. The result fields come with the end of the job."""

    id: str
    direction: NotRequired[Literal["transcribe", "synthesize"]]
    engine: NotRequired[str]
    phase: NotRequired[
        Literal["queued", "preparing", "transcribing", "synthesizing", "done", "failed"]
    ]
    progress: NotRequired[int]
    is_done: bool
    created_at: NotRequired[int]
    updated_at: NotRequired[int]
    voice: NotRequired[str]
    text: NotRequired[str]
    segments: NotRequired[list[TranscriptionSegment]]
    speech_spans: NotRequired[list[VoiceJobSpeechSpansItem]]
    audio: NotRequired[VoiceJobAudio]
    error: NotRequired[str]
    fallback: NotRequired[VoiceJobFallback]


SessionSuggestions: TypeAlias = list[JSONValue]


class TranscriptSearchHitsItemOffsetsItem(TypedDict):
    start: int
    end: int


class TranscriptSearchHitsItem(TypedDict):
    turn_id: str
    turn_position: int
    part: NotRequired[str]
    occurrence: int
    side: Literal["request", "reply", "thinking"]
    snippet: str
    offsets: list[TranscriptSearchHitsItemOffsetsItem]


class TranscriptSearch(TypedDict):
    hits: list[TranscriptSearchHitsItem]
    total: int
    next_offset: int | None


class TurnList(TypedDict):
    turns: list[TurnRecord]
    queue_paused: NotRequired[None | QueuePausedMarker]


OwnerTurnWaitTimeout: TypeAlias = None


class TurnSteps(TypedDict):
    """Whole steps of a turn, live or stored, by position. revisions lists every step
    of the turn.
    """

    turn_id: str
    revisions: list[StepRevision]
    steps: list[Step]


class TurnAttachments(TypedDict):
    attachments: list[TurnAttachment]


class TurnAttachmentLink(TypedDict):
    """The answer of GET /v1/sessions/:sid/turns/:tid/attachments/:aid/link. A media
    element cannot send the gateway token, so it opens content_url. The route
    answers 404 attachment-not-found for an unknown attachment.
    """

    content_url: str
    expires_at: int


class SessionUsageUsageExtensions(TypedDict):
    """Usage of extension children at all depths."""

    cost_usd: float
    input_tokens: int
    iteration_count: int
    output_tokens: int
    session_count: int


class RequestHealthBreakdownItem(TypedDict):
    label: str
    tokens: int
    path: NotRequired[str]


class RequestHealthRootsItemGuidance1(TypedDict):
    status: Literal["available"]
    path: str
    tokens: int


class RequestHealthRootsItemGuidance2(TypedDict):
    status: Literal["missing", "error"]


class RequestHealthRootsItem(TypedDict):
    path: str
    guidance: NotRequired[
        RequestHealthRootsItemGuidance1 | RequestHealthRootsItemGuidance2
    ]


class EmergencySummaryTokens(TypedDict):
    """The tokens of the summary call. A kind without tokens is absent, but not input
    and output.
    """

    input: int
    output: int
    cached: NotRequired[int]
    cache_created: NotRequired[int]
    reasoning: NotRequired[int]


class EmergencySummary(TypedDict):
    """A model call that summarized earlier work, because the input reached the
    threshold or the provider refused it as too long. Its cost is in the cost of the
    session. Its tokens are only here.
    """

    created_at: int
    provider: str
    model: str
    tokens: EmergencySummaryTokens
    cost_usd: float | None


class RequestHealth(TypedDict):
    """The input of the last measured model call against its budget. The gateway can
    add diagnostic fields.
    """

    last_request_tokens: int
    call: int
    turn: int
    iteration: int
    measured_at: int
    stale: bool
    projected_input_tokens: NotRequired[int]
    before_fold_input_tokens: NotRequired[int]
    budget_state: Literal[
        "budget-unreported",
        "within-budget",
        "fold-reminder",
        "over-budget",
        "input-limit",
    ]
    budget_tokens: NotRequired[int]
    reminder_tokens: NotRequired[int]
    model_input_limit: NotRequired[int]
    budget_used_percent: NotRequired[int]
    budget_used_ratio: NotRequired[float]
    budget_remaining_tokens: NotRequired[int]
    budget_overage_tokens: NotRequired[int]
    counted_projection: NotRequired[Literal["prepared-request", "logical-request"]]
    breakdown: NotRequired[list[RequestHealthBreakdownItem]]
    roots: NotRequired[list[RequestHealthRootsItem]]
    root_count: NotRequired[int]
    estimated_root_count: NotRequired[int]
    emergency_summaries: NotRequired[list[EmergencySummary]]


class SessionUsageUsageSubagents(TypedDict):
    """Usage of Council subagents at all depths."""

    active_count: int
    agent_count: int
    cost_usd: float
    input_tokens: int
    iteration_count: int
    output_tokens: int


class SessionUsageUsage(TypedDict):
    """The usage rollup, or null when the session has no turns and no extension
    children.
    """

    cache_read_share_percent: NotRequired[int]
    cost_usd: float
    duration_ms: int
    extensions: NotRequired[SessionUsageUsageExtensions]
    first_turn_at: NotRequired[int]
    fold_count: int
    health: NotRequired[RequestHealth]
    input_cache_read_tokens: int
    input_cache_write_tokens: int
    input_regular_tokens: int
    input_tokens: int
    iteration_count: int
    last_turn_at: NotRequired[int]
    model: NotRequired[str]
    output_reasoning_tokens: int
    output_tokens: int
    prompt_cache_estimated_sample_count: int
    prompt_cache_expired_count: int
    prompt_cache_rebuild_count: int
    prompt_cache_reusable_tokens: int
    prompt_cache_reused_tokens: int
    prompt_cache_sample_count: int
    provider: NotRequired[str]
    reusable_prefix_coverage_percent: NotRequired[int]
    reusable_prefix_estimated: bool
    subagents: NotRequired[SessionUsageUsageSubagents]
    tool_call_count: int
    tool_failure_count: int
    total_cost_usd: float
    turn_count: int


class SessionUsage(TypedDict):
    usage: SessionUsageUsage | None


class SdkInputCreated(TypedDict):
    request_id: str


ViewLog = TypedDict(
    "ViewLog",
    {
        "node_id": "str",
        "from": "int",
        "matched": "int",
        "total": "int",
        "lines": "list[str]",
        "line_numbers": "list[int]",
        "page_offsets": "NotRequired[list[int | None]]",
        "line_tones": "NotRequired[list[ViewTone | None]]",
    },
)


class McpAppRpcAnswerVariant1(TypedDict):
    """The answer to one MCP request of a hosted MCP App view: the raw MCP result, or a
    JSON-RPC error that the host gives to the view.
    """

    result: dict[str, JSONValue]


class McpAppRpcAnswerVariant2Error(TypedDict):
    code: int
    message: str


class McpAppRpcAnswerVariant2(TypedDict):
    """The answer to one MCP request of a hosted MCP App view: the raw MCP result, or a
    JSON-RPC error that the host gives to the view.
    """

    error: McpAppRpcAnswerVariant2Error


McpAppRpcAnswer: TypeAlias = McpAppRpcAnswerVariant1 | McpAppRpcAnswerVariant2


class DictationStart(TypedDict):
    media_path: str
    ticket: str


class VoiceState(TypedDict):
    voice_session_id: str
    capture_generation: int
    output_epoch: int
    capture: Literal["off", "muted", "live", "device_lost"]
    utterance: Literal["idle", "open", "provisional", "final", "admitted", "rejected"]
    running_turn_id: NotRequired[str]
    agent: Literal[
        "idle",
        "queued",
        "running",
        "waiting_for_input",
        "cancelling",
        "terminal",
    ]
    output: Literal[
        "idle",
        "committed",
        "synthesizing",
        "playing",
        "interrupted",
        "drained",
        "muted",
    ]


class VoiceLiveLimits(TypedDict):
    """The bounds of a live voice session. Each client reads them from the gateway."""

    sample_rate: int
    frame_ms: int
    frame_samples: int
    header_bytes: int
    input_buffer_ms: int
    output_credit_ms: int
    preroll_ms: int
    max_utterance_ms: int
    endpoint_silence_ms: int
    min_speech_ms: int
    lease_ms: int
    heartbeat_ms: int
    ticket_ms: int
    max_control_bytes: int
    max_sessions: int
    max_pending_utterances: int
    max_pending_segments: int
    max_projection_chars: int
    max_speech_segment_chars: int
    max_speech_segments: int
    max_admissions: int
    max_retained_sessions: int
    retention_ms: int
    max_pending_inputs: int


class VoiceLiveCapabilitiesEnginesAsr(TypedDict):
    available: bool
    engine: NotRequired[str]
    sample_rate: NotRequired[int]
    max_samples: NotRequired[int]
    providers: NotRequired[list[str]]
    languages: NotRequired[list[str]]
    concurrency: NotRequired[int]
    abort_bound_ms: NotRequired[int | None]


class VoiceLiveCapabilitiesEnginesTts(TypedDict):
    available: bool
    engine: NotRequired[str]
    sample_rate: NotRequired[int]
    providers: NotRequired[list[str]]
    max_characters: NotRequired[int]
    concurrency: NotRequired[int]
    abort_bound_ms: NotRequired[int | None]


class VoiceLiveCapabilitiesEngines(TypedDict):
    available: bool
    reason: NotRequired[str]
    asr: NotRequired[VoiceLiveCapabilitiesEnginesAsr]
    tts: NotRequired[VoiceLiveCapabilitiesEnginesTts]


class VoiceLiveCapabilitiesProfile(TypedDict):
    language: str
    privacy: str
    concurrency: int
    clients: list[str]
    mobile_qualified: bool
    playback_precision: str


class VoiceLiveCapabilities(TypedDict):
    """The answer of the live voice capabilities route. reason says why voice is not
    available. enabled is always true.
    """

    enabled: bool
    available: bool
    reason: str | None
    limits: VoiceLiveLimits
    engines: VoiceLiveCapabilitiesEngines | None
    profile: VoiceLiveCapabilitiesProfile


class VoiceLiveStart(TypedDict):
    """The answer to a live voice start. ticket opens media_path one time."""

    voice_session_id: str
    client_id: str
    media_path: str
    ticket: str
    state: VoiceState
    limits: VoiceLiveLimits
    capabilities: VoiceLiveCapabilities


class VoiceLiveClosed(TypedDict):
    """The answer to a live voice close."""

    closed: Literal[True]


class VoiceLiveReceipt(TypedDict):
    """The result of one spoken request. turn_id and status name the admitted turn.
    error says why there is no turn.
    """

    voice_session_id: str
    utterance_id: int
    idempotency_key: str
    text: str
    revision: int
    turn_id: NotRequired[str]
    status: NotRequired[str]
    error: NotRequired[str]


class VoiceLiveSnapshot(TypedDict):
    """The state of one live voice session and the result of each spoken request."""

    state: VoiceState
    receipts: list[VoiceLiveReceipt]


class SessionArchive(TypedDict):
    archived: list[str]
    working: list[str]
    dry_run: NotRequired[bool]


class SessionSearch(TypedDict):
    order: NotRequired[Literal["recent", "created", "name"]]
    query: NotRequired[str]
    sessions: list[SessionRecord]
    total: NotRequired[int]
    limit: NotRequired[int]
    has_more: bool
    next_cursor: NotRequired[str | None]


class SettingsProjectExtensions(TypedDict):
    """Project extensions of the context session. Only Machine settings show them."""

    target_id: str
    label: NotRequired[str]
    count: int
    names: list[str]


class SettingsExtensionAccessReview(TypedDict):
    id: str
    count: int


class SettingsExtension(TypedDict):
    name: str
    origin: Literal["built_in", "global", "project"]
    path: NotRequired[str]
    status: Literal["loaded", "stale", "failed"]
    error: NotRequired[str]
    access_review: NotRequired[SettingsExtensionAccessReview]


class SettingsGroupsItem(TypedDict):
    id: str
    title: str
    extension: NotRequired[SettingsExtension]
    toggles: list[Setting]


class Settings(TypedDict):
    scope: ToggleScope
    target_id: str | None
    label: NotRequired[str]
    revision: str
    lineage: NotRequired[list[SettingLevel]]
    project_extensions: NotRequired[SettingsProjectExtensions]
    groups: list[SettingsGroupsItem]


class SettingsItemsItemsValue1(TypedDict):
    setting: Setting


class ErrorResponseError1(TypedDict):
    type: Literal["input-too-long"]
    message: str
    input_tokens: int
    max_input_tokens: int
    is_public: NotRequired[Literal[True]]
    manifest_field: NotRequired[
        Literal[
            "activation",
            "activity",
            "alias",
            "automations",
            "contract",
            "ctx",
            "description",
            "detachable",
            "doc",
            "env",
            "extensions",
            "gates",
            "global_app",
            "grants",
            "hidden",
            "keybindings",
            "kind",
            "name",
            "network_filters",
            "op",
            "op_hooks",
            "params",
            "prompt",
            "prompt_audience",
            "providers",
            "session_app",
            "settings",
            "slash_commands",
            "symbol",
            "symbols",
            "tag",
            "varargs",
            "version",
        ]
    ]
    step: NotRequired[Literal["discovery", "registration", "authorize"]]
    upstream_status: NotRequired[int]
    upstream_url: NotRequired[str]
    upload_ids: NotRequired[list[str]]


class ErrorResponseError2(TypedDict):
    type: str
    message: str
    is_public: NotRequired[Literal[True]]
    manifest_field: NotRequired[
        Literal[
            "activation",
            "activity",
            "alias",
            "automations",
            "contract",
            "ctx",
            "description",
            "detachable",
            "doc",
            "env",
            "extensions",
            "gates",
            "global_app",
            "grants",
            "hidden",
            "keybindings",
            "kind",
            "name",
            "network_filters",
            "op",
            "op_hooks",
            "params",
            "prompt",
            "prompt_audience",
            "providers",
            "session_app",
            "settings",
            "slash_commands",
            "symbol",
            "symbols",
            "tag",
            "varargs",
            "version",
        ]
    ]
    step: NotRequired[Literal["discovery", "registration", "authorize"]]
    upstream_status: NotRequired[int]
    upstream_url: NotRequired[str]
    upload_ids: NotRequired[list[str]]


class SettingsItemsItemsValue2(TypedDict):
    status: int
    error: ErrorResponseError1 | ErrorResponseError2


class SettingsItems(TypedDict):
    items: dict[str, SettingsItemsItemsValue1 | SettingsItemsItemsValue2]


SettingsRead: TypeAlias = Settings | SettingsItems


class SettingPreviewResult(TypedDict):
    is_played: bool


class ExtensionReloadScopesItem(TypedDict):
    scope: Literal["global", "project"]
    dirs: list[str]
    loaded: int
    failed: int
    extensions: list[str]


class ExtensionReload(TypedDict):
    loaded: int
    reload_id: str
    failed: int
    scopes: list[ExtensionReloadScopesItem]


class Forgotten(TypedDict):
    is_forgotten: bool


class JobElidedPayload(TypedDict):
    id: NotRequired[str]
    is_elided: Literal[True]


JobEventPayload: TypeAlias = VoiceJob | JobElidedPayload


class VoiceModel(TypedDict):
    status: Literal["absent", "downloading", "ready", "failed", "unavailable"]
    engine: str
    progress: NotRequired[int]
    phase: NotRequired[str]
    reason: NotRequired[str]
    error: NotRequired[str | None]
    licenses: NotRequired[list[CapabilitySpeechModelLicensesItem]]


class SpeechVoices(TypedDict):
    engine: CapabilityVoiceEngine
    voices: list[CapabilitySpeechVoice]


class SpeechVoice(TypedDict):
    voice: CapabilitySpeechVoice


GenerationModelId: TypeAlias = str


GenerationBackendId: TypeAlias = Literal["llama.cpp", "mlx"]


class GenerationModelsModelsItem(TypedDict):
    id: GenerationModelId
    projector: bool
    backend: GenerationBackendId
    available: bool


class GenerationModelsBackendsItem(TypedDict):
    id: GenerationBackendId
    available: bool
    media: bool
    devices: list[str]
    reason: str | None


class GenerationModels(TypedDict):
    models: list[GenerationModelsModelsItem]
    backends: list[GenerationModelsBackendsItem]


class GenerationAnswer(TypedDict):
    text: str
    prompt_tokens: int
    generated_tokens: int


class DecisionModelVariantsInt8(TypedDict):
    installed: bool
    residency: Literal["cold", "loading", "ready"]


class DecisionModelVariants(TypedDict):
    int8: DecisionModelVariantsInt8


class DecisionModel(TypedDict):
    model_ref: str
    revision: str
    installed: bool
    residency: Literal["cold", "loading", "ready"]
    variants: DecisionModelVariants
    projector_installed: NotRequired[bool]
    license: NotRequired[str]
    license_url: NotRequired[str]
    notice: NotRequired[str]


class DecisionModels(TypedDict):
    models: list[DecisionModel]


DecisionPrecision: TypeAlias = Literal["int8"]


class DecisionAnswerRouting(TypedDict):
    model: str
    model_ref: str
    precision: NotRequired[DecisionPrecision]


class DecisionAnswer(TypedDict):
    model: str
    routing: DecisionAnswerRouting
    answers: dict[str, JSONValue]
    usage: NotRequired[dict[str, JSONValue]]


class WebLaunch(TypedDict):
    """A one-time code that connects a browser to this gateway. `vis-agent web` puts it
    in the URL fragment.
    """

    code: str
    expires_at: int
    gateway_id: str


class WebLaunchGrant(TypedDict):
    """What a redeemed launch code gives the browser: the gateway it reached and the
    token for its API.
    """

    gateway_id: str
    token: str
    require_token: bool
    machine_name: NotRequired[ConfigMachineName]


WebBrandHref: TypeAlias = str


class WebBrandLink(TypedDict):
    """One icon link of the header. It opens in a new tab."""

    icon: ViewAppIcon
    label: str
    href: WebBrandHref


class WebBrandTheme(TypedDict):
    """The only theme of the web app. While a brand has one, the app shows no theme
    choice. `base` names a theme that the app ships. `colors` replaces public
    `--vis-color-*` variables of that theme.
    """

    label: NotRequired[str]
    base: str
    colors: NotRequired[dict[str, str]]


class WebBrand(TypedDict):
    """The white label of the web app that this gateway serves. An absent key keeps the
    Vis default. A GET needs no token, because the app shows the brand before it
    connects.
    """

    name: NotRequired[str]
    logo: NotRequired[str]
    href: NotRequired[WebBrandHref]
    links: NotRequired[list[WebBrandLink]]
    theme: NotRequired[WebBrandTheme]


AutomationsAutomationId: TypeAlias = str


AutomationsName: TypeAlias = CommonNonBlankString


class AutomationsCronTrigger(TypedDict):
    """Five cron fields or a macro such as @daily. Without a time zone, the gateway
    uses its system time zone.
    """

    kind: Literal["cron"]
    expression: str
    timezone: NotRequired[str]


class AutomationsEveryTrigger(TypedDict):
    """A fixed interval from the creation time of the automation."""

    kind: Literal["every"]
    seconds: int


AutomationsTimestamp: TypeAlias = int


class AutomationsOnceTrigger(TypedDict):
    """One run at a time. A run that the gateway missed starts late, but not more than
    one day late.
    """

    kind: Literal["once"]
    at: AutomationsTimestamp


AutomationsWebhookFilter = TypedDict(
    "AutomationsWebhookFilter",
    {
        "field": "str",
        "equals": "NotRequired[str | float | bool | None]",
        "contains": "NotRequired[str]",
        "in": "NotRequired[list[str | float | bool]]",
    },
)


class AutomationsWebhookTrigger(TypedDict):
    """A signed POST to /v1/hooks/{automation_id}. github checks X-Hub-Signature-256.
    standard checks webhook-id, webhook-timestamp and webhook-signature. generic
    checks X-Webhook-Timestamp and X-Webhook-Signature-V2. token compares X-Gitlab-
    Token, X-Webhook-Token or a bearer token. An empty events list accepts every
    event.
    """

    kind: Literal["webhook"]
    signature: Literal["github", "standard", "generic", "token"]
    events: NotRequired[list[str]]
    filters: NotRequired[list[AutomationsWebhookFilter]]


AutomationsTrigger: TypeAlias = (
    AutomationsCronTrigger
    | AutomationsEveryTrigger
    | AutomationsOnceTrigger
    | AutomationsWebhookTrigger
)


AutomationsPrompt: TypeAlias = CommonNonBlankString


class AutomationsSessionTarget(TypedDict):
    """Run in one existing session."""

    mode: Literal["session"]
    session_id: str


class AutomationsNewTarget(TypedDict):
    """Start a new session for each run and keep it."""

    mode: Literal["new"]
    root: NotRequired[str]
    space_id: NotRequired[str]


class AutomationsTemporaryTarget(TypedDict):
    """Start a new session for each run and delete it after the run. The run keeps the
    answer.
    """

    mode: Literal["temporary"]
    root: NotRequired[str]


class AutomationsPersistentTarget(TypedDict):
    """Run in one session that Vis starts at the first run and keeps for the next runs.
    When that session is gone, the next run starts a new one.
    """

    mode: Literal["persistent"]
    root: NotRequired[str]


AutomationsTarget: TypeAlias = (
    AutomationsSessionTarget
    | AutomationsNewTarget
    | AutomationsTemporaryTarget
    | AutomationsPersistentTarget
)


AutomationsRunEventType: TypeAlias = Literal[
    "run.completed",
    "run.failed",
    "run.cancelled",
    "run.skipped",
    "run.unknown",
]


class AutomationsCallback(TypedDict):
    """POST each run event to this URL, signed as Standard Webhooks with the callback
    secret. Without events, all events are sent.
    """

    url: str
    events: NotRequired[list[AutomationsRunEventType]]


class AutomationsDelivery(TypedDict):
    """The delivery of a stored automation. Without a choice, push is on and there is
    no callback.
    """

    push: bool
    callback: AutomationsCallback | None


class AutomationsModelPin(TypedDict):
    provider: NotRequired[str]
    model: str


class AutomationsWebhookEndpoint(TypedDict):
    """The gateway path that receives webhook POSTs for this automation."""

    path: str


class AutomationsSecretsState(TypedDict):
    webhook: bool
    callback: bool


AutomationsExtensionAutomationKey: TypeAlias = str


class AutomationsAutomationOwner(TypedDict):
    """The extension that declares this automation. A run calls the run callback of the
    extension and no model. The extension owns the definition: a client can only
    pause, resume, run or delete it. The extension, the key and the root identify
    one automation.
    """

    extension: CommonNonBlankString
    key: AutomationsExtensionAutomationKey
    root: str


AutomationsRunTriggerKind: TypeAlias = Literal[
    "cron",
    "every",
    "once",
    "webhook",
    "manual",
]


AutomationsRunStatus: TypeAlias = Literal[
    "queued",
    "running",
    "completed",
    "failed",
    "cancelled",
    "skipped",
    "unknown",
]


class AutomationsRun(TypedDict):
    """One claimed trigger. A run that was queued or running when its gateway stopped
    becomes unknown and never runs again.
    """

    id: AutomationsAutomationId
    automation_id: AutomationsAutomationId
    automation_name: AutomationsName
    trigger: AutomationsRunTriggerKind
    status: AutomationsRunStatus
    reason: str | None
    scheduled_at: AutomationsTimestamp | None
    created_at: AutomationsTimestamp
    started_at: AutomationsTimestamp | None
    finished_at: AutomationsTimestamp | None
    session_id: str | None
    turn_id: str | None
    answer: str | None
    error: str | None
    is_silent: bool


class AutomationsAutomation(TypedDict):
    id: AutomationsAutomationId
    name: AutomationsName
    enabled: bool
    triggers: list[AutomationsTrigger]
    prompt: AutomationsPrompt
    target: AutomationsTarget
    delivery: AutomationsDelivery
    model: AutomationsModelPin | None
    deliver_only: bool
    created_at: AutomationsTimestamp
    updated_at: AutomationsTimestamp
    next_run_at: AutomationsTimestamp | None
    webhook: AutomationsWebhookEndpoint | None
    secrets: AutomationsSecretsState
    owner: AutomationsAutomationOwner | None
    last_run: AutomationsRun | None


class AutomationsAutomationList(TypedDict):
    automations: list[AutomationsAutomation]


AutomationsList: TypeAlias = AutomationsAutomationList


class AutomationsRunList(TypedDict):
    runs: list[AutomationsRun]


class AutomationsAutomationDeleted(TypedDict):
    id: AutomationsAutomationId
    is_deleted: Literal[True]


AutomationsDeleted: TypeAlias = AutomationsAutomationDeleted


AutomationsSecretKind: TypeAlias = Literal["webhook", "callback"]


class AutomationsSecretCreated(TypedDict):
    kind: AutomationsSecretKind
    secret: str


class AutomationsWebhookResult(TypedDict):
    status: Literal["accepted", "duplicate", "ignored"]
    run_id: AutomationsAutomationId | None
    reason: Literal["disabled", "event", "filter", "delivery"] | None


class DecisionRequestVariant1QuestionsValue1(TypedDict):
    type: Literal["choice"]
    instructions: str | int | float | bool | list[JSONValue] | dict[str, JSONValue]
    criteria: dict[str, CommonNonBlankString] | list[CommonNonBlankString]


class DecisionRequestVariant1QuestionsValue2(TypedDict):
    type: Literal["score"]
    instructions: str | int | float | bool | list[JSONValue] | dict[str, JSONValue]
    criteria: list[CommonNonBlankString]


class DecisionRequestVariant1QuestionsValue3Criteria2(TypedDict):
    true: CommonNonBlankString
    false: CommonNonBlankString


class DecisionRequestVariant1QuestionsValue3(TypedDict):
    type: Literal["noul"]
    instructions: str | int | float | bool | list[JSONValue] | dict[str, JSONValue]
    criteria: NotRequired[None | DecisionRequestVariant1QuestionsValue3Criteria2]


class DecisionRequestVariant1(TypedDict):
    precision: NotRequired[DecisionPrecision]
    model: NotRequired[Literal["d3-edge", "d1-omni-600M", "d1-3B"]]
    state: str | dict[str, JSONValue] | list[JSONValue] | None
    questions: dict[
        str,
        (
            DecisionRequestVariant1QuestionsValue1
            | DecisionRequestVariant1QuestionsValue2
            | DecisionRequestVariant1QuestionsValue3
        ),
    ]
    images: NotRequired[list[str]]
    files: NotRequired[list[str]]


class DecisionRequestVariant2(TypedDict):
    precision: NotRequired[DecisionPrecision]
    model: NotRequired[Literal["d3-edge", "d1-omni-600M", "d1-3B"]]
    state: str | dict[str, JSONValue] | list[JSONValue] | None
    task: Literal["routing", "tool_selection"]
    criteria: list[CommonNonBlankString]
    images: NotRequired[list[str]]
    files: NotRequired[list[str]]


class DecisionRequestVariant3(TypedDict):
    precision: NotRequired[DecisionPrecision]
    model: NotRequired[Literal["d3-edge", "d1-omni-600M", "d1-3B"]]
    state: str | dict[str, JSONValue] | list[JSONValue] | None
    task: Literal["intent", "relevance", "interruption", "completion"]
    images: NotRequired[list[str]]
    files: NotRequired[list[str]]


DecisionRequest: TypeAlias = (
    DecisionRequestVariant1 | DecisionRequestVariant2 | DecisionRequestVariant3
)


ClientCallAttachments: TypeAlias = list[str]


class ClientCallResultVariant1(TypedDict):
    attachments: NotRequired[ClientCallAttachments]
    status: Literal["success"]
    result: JSONValue


class ClientCallResultVariant2Error(TypedDict):
    type: str
    message: str


class ClientCallResultVariant2(TypedDict):
    attachments: NotRequired[ClientCallAttachments]
    status: Literal["failure"]
    error: ClientCallResultVariant2Error


ClientCallResult: TypeAlias = ClientCallResultVariant1 | ClientCallResultVariant2


class SubscriptionReady(TypedDict):
    """The payload of subscription.ready: the fields after type and session_id."""

    audit_after_ms: NotRequired[Literal[300000]]
    cursor: int
    current_turn_id: str | None
    is_live: bool
    server_time_ms: int
    goal: None | SessionGoal
    tasks: NotRequired[list[Task]]
    tasks_seq: NotRequired[int]
    type: Literal["subscription.ready"]
    session_id: str


ExtensionJsonType: TypeAlias = Literal[
    "null",
    "boolean",
    "integer",
    "number",
    "string",
    "array",
    "object",
]


ExtensionIdentifier: TypeAlias = str


class ExtensionParameter(TypedDict):
    name: CommonNonBlankString
    type: ExtensionJsonType | list[ExtensionJsonType]
    required: bool
    default: NotRequired[JSONValue]
    aliases: NotRequired[list[ExtensionIdentifier]]
    doc: NotRequired[str]


class BlockUpdatedData(TypedDict):
    """The `data` of an event of type `block.updated`."""

    step_id: str
    base_revision: int
    revision: int
    block: StepBlock
    row_ids: NotRequired[list[str]]
    run: NotRequired[TraceRun]
    schema: int
    ts: int


class ContextUpdatedData(TypedDict):
    """The `data` of an event of type `context.updated`."""

    utilization: dict[str, JSONValue]
    schema: int
    ts: int


class EventElidedData(TypedDict):
    """The `data` of an event of type `event.elided`."""

    event_type: str
    reason: Literal["frame_size", "replay_unavailable"]
    step_id: NotRequired[str]
    view_id: NotRequired[str]
    scope: NotRequired[Literal["fleet"]]
    schema: int
    ts: int


class ExtensionsReloadedData(TypedDict):
    """The `data` of an event of type `extensions.reloaded`."""

    reload_id: str
    schema: int
    ts: int


NoticeLevel: TypeAlias = Literal["info", "success", "warn", "error"]


class NotificationData(TypedDict):
    """The `data` of an event of type `notification`."""

    text: str
    level: NoticeLevel
    extension: NotRequired[str]
    notice_id: NotRequired[str]
    title: NotRequired[str]
    duration_ms: NotRequired[int]
    scope: Reach
    schema: int
    ts: int


class ProviderLimitsChangedData(TypedDict):
    """The `data` of an event of type `provider.limits_changed`."""

    provider_id: str
    schema: int
    ts: int


class QueuePausedData(TypedDict):
    """The `data` of an event of type `queue.paused`."""

    reason: QueuePauseReason
    held: int
    schema: int
    ts: int


class QueueResumedData(TypedDict):
    """The `data` of an event of type `queue.resumed`."""

    is_auto: bool
    schema: int
    ts: int


class SecretsStoredData(TypedDict):
    """The `data` of an event of type `secrets.stored`."""

    secrets: list[SecretInfo]
    origin: Literal["request", "tool"]
    schema: int
    ts: int


class SessionAgentNameUpdatedData(TypedDict):
    """The `data` of an event of type `session.agent_name_updated`."""

    agent_name: str | None
    schema: int
    ts: int


AttachEpoch: TypeAlias = str


class TurnStartedPayloadAttachmentsItem(TypedDict):
    """Bound nested metadata and allow inline bytes in the turn request. The start
    event omits base64 data.
    """

    filename: NotRequired[str]
    media_type: NotRequired[str]
    reference: NotRequired[str]
    kind: NotRequired[str]
    size: NotRequired[int]
    native_input: NotRequired[bool]
    origin: NotRequired[AttachmentOrigin]


class TurnStartedPayload(TypedDict):
    """The payload of turn.started."""

    turn_id: str
    position: NotRequired[int]
    created_at: NotRequired[int]
    request: NotRequired[str | None]
    display_request: NotRequired[str | None]
    author: NotRequired[MessageAuthor]
    request_kind: NotRequired[RequestKind]
    council: NotRequired[TurnCouncil | None]
    started_at: NotRequired[int]
    is_queued: NotRequired[bool]
    resumed: NotRequired[bool]
    idempotency_key: NotRequired[str]
    attachments: NotRequired[list[TurnStartedPayloadAttachmentsItem]]


class TurnProgressPayloadTranscription(TypedDict):
    """The recording that the turn waits on: its position among the recordings without
    words, and the percent that is text already.
    """

    recording: int
    recordings: int
    percent: NotRequired[int]


class TurnProgressPayloadExtensionWait(TypedDict):
    stage: Literal["waiting", "preparing"]
    started_at: int
    package: NotRequired[str]


class TurnProgressPayloadError(TypedDict):
    """With progress provider-retry: why the request is sent again."""

    type: NotRequired[str]
    message: str


class TurnProgressPayload(TypedDict):
    """The payload of turn.progress: what the turn does now. busy_ms, silent_ms and
    deadline_in_ms are clocks of a long wait.
    """

    turn_id: str
    position: NotRequired[int]
    created_at: NotRequired[int]
    progress: str
    display_language: NotRequired[RuntimeDisplayLanguage]
    iteration: NotRequired[int]
    reason: NotRequired[str]
    model: NotRequired[str]
    cmd: NotRequired[str]
    op: NotRequired[str]
    phrase: NotRequired[str]
    label: NotRequired[str]
    busy_ms: NotRequired[int]
    deadline_in_ms: NotRequired[int]
    cpu_percent: NotRequired[float]
    silent_ms: NotRequired[int]
    connection: NotRequired[Literal["alive", "silent"]]
    awaiting_output: NotRequired[bool]
    deadline_action: NotRequired[Literal["retry", "timeout"]]
    transcription: NotRequired[TurnProgressPayloadTranscription]
    extension_wait: NotRequired[TurnProgressPayloadExtensionWait]
    attempt: NotRequired[int]
    max_retries: NotRequired[int]
    delay_ms: NotRequired[int]
    error: NotRequired[TurnProgressPayloadError]


class AttachTranscript(TypedDict):
    """The running turn at attach: its start, the revision of every step, and the open
    step. open_step is absent when no step is open or when it does not fit; then the
    client reads it.
    """

    turn_id: str
    start: TurnStartedPayload
    is_start_truncated: NotRequired[Literal[True]]
    steps: list[StepRevision]
    open_step: NotRequired[Step]
    progress: NotRequired[TurnProgressPayload]


class SessionAttached(TypedDict):
    type: Literal["session.attached"]
    session_id: AttachSessionId
    attach_id: AttachId
    epoch: AttachEpoch
    seq: int
    reset: bool
    is_live: bool
    server_time_ms: int
    missed: NotRequired[list[SessionEvent]]
    turn: AttachTranscript | None


class SessionCreatedData(TypedDict):
    """The `data` of an event of type `session.created`."""

    root: NotRequired[str]
    project_id: NotRequired[str]
    space_ids: NotRequired[list[str]]
    schema: int
    ts: int


class SessionDeletedData(TypedDict):
    """The `data` of an event of type `session.deleted`."""

    schema: int
    ts: int


class SessionDetail(TypedDict):
    type: Literal["session.detail"]
    session_id: AttachSessionId
    attach_id: AttachId
    goal: None | SessionGoal
    agent_name: NotRequired[str]
    tasks: list[Task]
    tasks_seq: int
    agents: list[AgentsAgent]
    team_clocks: list[AgentsTeamClock]


class SessionGoalUpdatedData(TypedDict):
    """The `data` of an event of type `session.goal_updated`."""

    goal: None | SessionGoal
    schema: int
    ts: int


class SessionModelUpdatedData(TypedDict):
    """The `data` of an event of type `session.model_updated`."""

    provider: str | None
    model: str | None
    account: NotRequired[str | None]
    reason: NotRequired[str]
    schema: int
    ts: int


class SessionPromptSuggestedData(TypedDict):
    """The `data` of an event of type `session.prompt_suggested`."""

    text: str
    schema: int
    ts: int


class SessionStatusData(TypedDict):
    """The `data` of an event of type `session.status`."""

    is_live: bool
    is_awaiting_input: bool
    awaiting_input_count: int
    current_turn_id: str | None
    schema: int
    ts: int


class TeamChange(TypedDict):
    """The change of one team row since the last row that the gateway pushed for that
    child. Each key other than session_id has a value of the agent row shape, or
    null when the key went away. Null and a missing key mean the same: the gateway
    sends a key that becomes null or goes away once as null, and a key that is null
    or missing in both rows not at all. A client removes a key with a null value
    from the row. A lifecycle or request change never comes as a change: it comes as
    a whole row in agents.
    """

    session_id: str
    activity: NotRequired[str | None]
    note: NotRequired[str | None]


class SessionTeamUpdatedData(TypedDict):
    """The `data` of an event of type `session.team_updated`."""

    team: SessionTeam
    child_id: NotRequired[str]
    agents: list[AgentsAgent]
    changes: NotRequired[list[TeamChange]]
    team_clocks: NotRequired[list[AgentsTeamClock]]
    removed: NotRequired[list[str]]
    schema: int
    ts: int


class SessionTitleUpdatedData(TypedDict):
    """The `data` of an event of type `session.title_updated`."""

    title: str
    titled_session_id: NotRequired[str]
    schema: int
    ts: int


class SettingsTarget(TypedDict):
    scope: ToggleScope
    target_id: NotRequired[str]


class SettingsChangedData(TypedDict):
    """The `data` of an event of type `settings.changed`."""

    target: SettingsTarget
    id: NotRequired[str]
    schema: int
    ts: int


class SpeechCommittedData(TypedDict):
    """The `data` of an event of type `speech.committed`."""

    position: NotRequired[int]
    created_at: NotRequired[int]
    iteration: int
    segment_index: int
    source: str
    block_id: str
    phase: NotRequired[str | None]
    text: str
    source_start: int
    source_end: int
    schema: int
    ts: int


class SpeechInvalidatedData(TypedDict):
    """The `data` of an event of type `speech.invalidated`."""

    position: NotRequired[int]
    created_at: NotRequired[int]
    reason: str
    schema: int
    ts: int


class StepTextData(TypedDict):
    """The `data` of an event of type `step.text`."""

    step_id: str
    base_revision: int
    revision: int
    field: Literal["thinking", "assistant_prose"]
    offset: int
    text: str
    run: NotRequired[TraceRun]
    schema: int
    ts: int


class StepUpdatedData(TypedDict):
    """The `data` of an event of type `step.updated`."""

    step: Step
    previous: NotRequired[StepRevision]
    schema: int
    ts: int


AttachStreamId: TypeAlias = str


class StreamReady(TypedDict):
    type: Literal["stream.ready"]
    stream_id: AttachStreamId
    epoch: AttachEpoch
    server_time_ms: int
    max_sessions: Literal[32]


class SubscriptionReadyData(TypedDict):
    """The `data` of an event of type `subscription.ready`."""

    audit_after_ms: NotRequired[Literal[300000]]
    current_turn_id: str | None
    is_live: bool
    server_time_ms: int
    goal: None | SessionGoal
    tasks: NotRequired[list[Task]]
    tasks_seq: NotRequired[int]


class TaskEndedData(TypedDict):
    """The `data` of an event of type `task.ended`."""

    task: Task
    schema: int
    ts: int


class TaskStartedData(TypedDict):
    """The `data` of an event of type `task.started`."""

    task: Task
    schema: int
    ts: int


class TaskUpdatedData(TypedDict):
    """The `data` of an event of type `task.updated`."""

    task: Task
    schema: int
    ts: int


class TurnAttachmentUpdatedData(TypedDict):
    """The `data` of an event of type `turn.attachment_updated`."""

    attachment_id: str
    change: Literal["measures", "words"]
    position: NotRequired[int]
    created_at: NotRequired[int]
    schema: int
    ts: int


class TurnCancelledData(TypedDict):
    """The `data` of an event of type `turn.cancelled`."""

    steps: NotRequired[list[StepRevision]]
    position: NotRequired[int]
    created_at: NotRequired[int]
    status: TurnSettledStatus
    request_kind: NotRequired[RequestKind]
    subagent: NotRequired[bool]
    idempotency_key: NotRequired[str]
    content: NotRequired[list[ContentBlock]]
    error: NotRequired[str]
    schema: int
    ts: int


class TurnCompletedData(TypedDict):
    """The `data` of an event of type `turn.completed`."""

    steps: NotRequired[list[StepRevision]]
    position: NotRequired[int]
    created_at: NotRequired[int]
    status: TurnSettledStatus
    request_kind: NotRequired[RequestKind]
    subagent: NotRequired[bool]
    idempotency_key: NotRequired[str]
    content: NotRequired[list[ContentBlock]]
    error: NotRequired[str]
    schema: int
    ts: int


class TurnFailedData(TypedDict):
    """The `data` of an event of type `turn.failed`."""

    steps: NotRequired[list[StepRevision]]
    position: NotRequired[int]
    created_at: NotRequired[int]
    status: TurnSettledStatus
    request_kind: NotRequired[RequestKind]
    subagent: NotRequired[bool]
    idempotency_key: NotRequired[str]
    content: NotRequired[list[ContentBlock]]
    error: NotRequired[str]
    schema: int
    ts: int


class TurnInterruptedData(TypedDict):
    """The `data` of an event of type `turn.interrupted`."""

    steps: NotRequired[list[StepRevision]]
    position: NotRequired[int]
    created_at: NotRequired[int]
    status: TurnSettledStatus
    request_kind: NotRequired[RequestKind]
    subagent: NotRequired[bool]
    idempotency_key: NotRequired[str]
    content: NotRequired[list[ContentBlock]]
    error: NotRequired[str]
    schema: int
    ts: int


class TurnProgressDataTranscription(TypedDict):
    """The recording that the turn waits on: its position among the recordings without
    words, and the percent that is text already.
    """

    recording: int
    recordings: int
    percent: NotRequired[int]


class TurnProgressDataExtensionWait(TypedDict):
    stage: Literal["waiting", "preparing"]
    started_at: int
    package: NotRequired[str]


class TurnProgressDataError(TypedDict):
    """With progress provider-retry: why the request is sent again."""

    type: NotRequired[str]
    message: str


class TurnProgressData(TypedDict):
    """The `data` of an event of type `turn.progress`."""

    position: NotRequired[int]
    created_at: NotRequired[int]
    progress: str
    display_language: NotRequired[RuntimeDisplayLanguage]
    iteration: NotRequired[int]
    reason: NotRequired[str]
    model: NotRequired[str]
    cmd: NotRequired[str]
    op: NotRequired[str]
    phrase: NotRequired[str]
    label: NotRequired[str]
    busy_ms: NotRequired[int]
    deadline_in_ms: NotRequired[int]
    cpu_percent: NotRequired[float]
    silent_ms: NotRequired[int]
    connection: NotRequired[Literal["alive", "silent"]]
    awaiting_output: NotRequired[bool]
    deadline_action: NotRequired[Literal["retry", "timeout"]]
    transcription: NotRequired[TurnProgressDataTranscription]
    extension_wait: NotRequired[TurnProgressDataExtensionWait]
    attempt: NotRequired[int]
    max_retries: NotRequired[int]
    delay_ms: NotRequired[int]
    error: NotRequired[TurnProgressDataError]
    schema: int
    ts: int


class TurnQueuedData(TypedDict):
    """The `data` of an event of type `turn.queued`."""

    position: NotRequired[int]
    created_at: NotRequired[int]
    request: str
    deliver: TurnDelivery
    idempotency_key: NotRequired[str]
    request_preview: NotRequired[str]
    attachment_previews: NotRequired[list[AttachmentPreview]]
    display_request: NotRequired[str]
    schema: int
    ts: int


class TurnQueuedDeletedData(TypedDict):
    """The `data` of an event of type `turn.queued.deleted`."""

    position: NotRequired[int]
    created_at: NotRequired[int]
    request: NotRequired[str]
    reason: NotRequired[str]
    attachments: NotRequired[list[AttachmentPreview]]
    schema: int
    ts: int


class TurnQueuedDrainedData(TypedDict):
    """The `data` of an event of type `turn.queued.drained`."""

    position: NotRequired[int]
    created_at: NotRequired[int]
    schema: int
    ts: int


class TurnQueuedMovedData(TypedDict):
    """The `data` of an event of type `turn.queued.moved`."""

    position: NotRequired[int]
    created_at: NotRequired[int]
    queue: list[str]
    schema: int
    ts: int


class TurnQueuedSentData(TypedDict):
    """The `data` of an event of type `turn.queued.sent`."""

    position: NotRequired[int]
    created_at: NotRequired[int]
    into_turn_id: str
    iteration: NotRequired[int]
    schema: int
    ts: int


class TurnQueuedUpdatedData(TypedDict):
    """The `data` of an event of type `turn.queued.updated`."""

    position: NotRequired[int]
    created_at: NotRequired[int]
    request: str
    deliver: TurnDelivery
    display_request: NotRequired[str]
    request_preview: NotRequired[str]
    attachment_previews: NotRequired[list[AttachmentPreview]]
    edit: NotRequired[QueuedTurnEditHold]
    schema: int
    ts: int


class TurnStartedDataAttachmentsItem(TypedDict):
    """Bound nested metadata and allow inline bytes in the turn request. The start
    event omits base64 data.
    """

    filename: NotRequired[str]
    media_type: NotRequired[str]
    reference: NotRequired[str]
    kind: NotRequired[str]
    size: NotRequired[int]
    native_input: NotRequired[bool]
    origin: NotRequired[AttachmentOrigin]


class TurnStartedData(TypedDict):
    """The `data` of an event of type `turn.started`."""

    position: NotRequired[int]
    created_at: NotRequired[int]
    request: NotRequired[str | None]
    display_request: NotRequired[str | None]
    author: NotRequired[MessageAuthor]
    request_kind: NotRequired[RequestKind]
    council: NotRequired[TurnCouncil | None]
    started_at: NotRequired[int]
    is_queued: NotRequired[bool]
    resumed: NotRequired[bool]
    idempotency_key: NotRequired[str]
    attachments: NotRequired[list[TurnStartedDataAttachmentsItem]]
    schema: int
    ts: int


class ViewCloseData(TypedDict):
    """The `data` of an event of type `view.close`."""

    record_turn_id: NotRequired[str | None]
    schema: int
    ts: int


class ViewOpenData(TypedDict):
    """The `data` of an event of type `view.open`."""

    schema: int
    ts: int


class ViewPatchData(TypedDict):
    """The `data` of an event of type `view.patch`."""

    schema: int
    ts: int


class VoiceAdmissionData(TypedDict):
    """The `data` of an event of type `voice.admission`."""

    voice_session_id: str
    utterance_id: int
    idempotency_key: str
    text: str
    revision: int
    status: NotRequired[str]
    error: NotRequired[str]
    position: NotRequired[int]
    created_at: NotRequired[int]
    schema: int
    ts: int


class VoiceInputOverflowData(TypedDict):
    """The `data` of an event of type `voice.input_overflow`."""

    voice_session_id: str
    capture_generation: int
    operation: str
    active_operation: str | None
    active_duration_ms: int
    queue_depth: int
    buffered_ms: int
    audio_frames: int
    schema: int
    ts: int


class VoicePlaybackData(TypedDict):
    """The `data` of an event of type `voice.playback`."""

    voice_session_id: str
    segment_id: int
    position: NotRequired[int]
    created_at: NotRequired[int]
    output_epoch: int
    generated: int
    played: int
    reason: str
    schema: int
    ts: int


class VoiceSpeechData(TypedDict):
    """The `data` of an event of type `voice.speech`."""

    id: int
    epoch: int
    position: NotRequired[int]
    created_at: NotRequired[int]
    source: str
    generated: int
    sent: int
    played: int
    finished: bool
    schema: int
    ts: int


class VoiceUtteranceData(TypedDict):
    """The `data` of an event of type `voice.utterance`."""

    voice_session_id: str
    utterance_id: int
    idempotency_key: str
    text: str
    revision: int
    schema: int
    ts: int


RESPONSE_TYPES: dict[str, str] = {
    "DELETE /v1/apps/:view-id": "SdkViewStatus",
    "DELETE /v1/apps/:view-id/watch/:watch-id": "SdkViewWatchReply",
    "DELETE /v1/automations/:automation-id": "AutomationsDeleted",
    "DELETE /v1/clients/:cid": "ClientRelease",
    "DELETE /v1/devices/:token": "Removed",
    "DELETE /v1/mcp/servers/:name": "McpDeleted",
    "DELETE /v1/providers/:provider-id": "RouterFleet",
    "DELETE /v1/secrets/:name/cache": "SdkFsBoolean",
    "DELETE /v1/sessions/:sid/client-extensions": "EmptyObject",
    "DELETE /v1/sessions/:sid/secrets/:name": "SdkFsBoolean",
    "DELETE /v1/sessions/:sid/spaces/:gid": "SessionRecord",
    "DELETE /v1/sessions/:sid/turns/:tid": "TurnCancel",
    "DELETE /v1/sessions/:sid/views/input/:view-id": "EmptyObject",
    "DELETE /v1/sessions/:sid/views/live/:view-id": "SdkViewStatus",
    "DELETE /v1/sessions/:sid/views/live/:view-id/watch/:watch-id": "SdkViewWatchReply",
    "DELETE /v1/sessions/:sid/voice/live/:vid": "VoiceLiveClosed",
    "DELETE /v1/spaces/:gid": "SpaceDeleted",
    "DELETE /v1/speech/jobs/:job-id": "Forgotten",
    "DELETE /v1/speech/voices/:voice-id": "Forgotten",
    "DELETE /v1/state/:owner/:key": "SdkNullValue",
    "DELETE /v1/voice/jobs/:job-id": "Forgotten",
    "GET /healthz": "Health",
    "GET /openapi.json": "OpenapiDocument",
    "GET /readyz": "Health",
    "GET /v1/admin/status": "GatewayStatus",
    "GET /v1/apps": "AppList",
    "GET /v1/apps/:view-id": "AppView",
    "GET /v1/apps/:view-id/events": "SdkViewEvents",
    "GET /v1/apps/:view-id/state": "SdkViewState",
    "GET /v1/apps/:view-id/watch/:watch-id": "SdkViewWatchReply",
    "GET /v1/automations": "AutomationsList",
    "GET /v1/automations/runs": "AutomationsRunList",
    "GET /v1/automations/runs/:run-id": "AutomationsRun",
    "GET /v1/capabilities": "Capabilities",
    "GET /v1/decisions/models": "DecisionModels",
    "GET /v1/decisions/models/:model-ref": "DecisionModel",
    "GET /v1/devices": "Devices",
    "GET /v1/fs": "FsListing",
    "GET /v1/generate/models": "GenerationModels",
    "GET /v1/mcp/servers": "McpServers",
    "GET /v1/models": "ModelsCatalog",
    "GET /v1/projects": "ProjectList",
    "GET /v1/projects/overview": "ProjectOverview",
    "GET /v1/provider-presets": "ProviderPresets",
    "GET /v1/providers/:provider-id/accounts/:account-id/limits": "ProviderLimits",
    "GET /v1/providers/:provider-id/accounts/:account-id/status": "ProviderStatus",
    "GET /v1/providers/:provider-id/limits": "ProviderLimits",
    "GET /v1/providers/:provider-id/status": "ProviderStatus",
    "GET /v1/proxy": "Proxy",
    "GET /v1/resources": "RunningProcesses",
    "GET /v1/router": "RouterFleet",
    "GET /v1/runtimes": "RuntimeList",
    "GET /v1/sessions": "SessionList",
    "GET /v1/sessions/:sid": "SessionRecord",
    "GET /v1/sessions/:sid/activity/:aid": "ActivityPage",
    "GET /v1/sessions/:sid/agents/:child-id/timeline": "AgentTimeline",
    "GET /v1/sessions/:sid/alert": "SessionAlert",
    "GET /v1/sessions/:sid/app-launchers": "SessionAppLaunchers",
    "GET /v1/sessions/:sid/artifacts": "SessionArtifacts",
    "GET /v1/sessions/:sid/client-calls": "ClientCalls",
    "GET /v1/sessions/:sid/context": "SessionContext",
    "GET /v1/sessions/:sid/council": "CouncilBinding",
    "GET /v1/sessions/:sid/council/entries": "CouncilEntryPage",
    "GET /v1/sessions/:sid/council/entries/:entry-id": "CouncilEntryRecord",
    "GET /v1/sessions/:sid/council/members": "CouncilMembers",
    "GET /v1/sessions/:sid/council/threads": "CouncilThreadPage",
    "GET /v1/sessions/:sid/events-since": "SessionEvents",
    "GET /v1/sessions/:sid/forks": "SessionForkTurns",
    "GET /v1/sessions/:sid/fs/file": "FilePreview",
    "GET /v1/sessions/:sid/fs/openers": "FileOpeners",
    "GET /v1/sessions/:sid/goals": "SessionGoals",
    "GET /v1/sessions/:sid/history": "SessionHistory",
    "GET /v1/sessions/:sid/history/text": "HistoryText",
    "GET /v1/sessions/:sid/iterations/:iid/attachments/:idx/link": "AttachmentLink",
    "GET /v1/sessions/:sid/iterations/:iid/attachments/:idx/visualization": "VisualizationState",
    "GET /v1/sessions/:sid/prompt": "SessionPrompt",
    "GET /v1/sessions/:sid/prompt-audit": "PromptAudit",
    "GET /v1/sessions/:sid/resources": "SessionResources",
    "GET /v1/sessions/:sid/secrets": "SecretList",
    "GET /v1/sessions/:sid/shell": "SdkShellList",
    "GET /v1/sessions/:sid/shell/:shell-id": "SdkShell",
    "GET /v1/sessions/:sid/shell/:shell-id/output": "ShellText",
    "GET /v1/sessions/:sid/suggest": "SessionSuggestions",
    "GET /v1/sessions/:sid/tasks": "TaskList",
    "GET /v1/sessions/:sid/tasks/:task-id": "TaskStatus",
    "GET /v1/sessions/:sid/tasks/:task-id/log": "TaskLog",
    "GET /v1/sessions/:sid/trajectory.json": "SessionAtif",
    "GET /v1/sessions/:sid/transcript": "TranscriptRecord",
    "GET /v1/sessions/:sid/transcript/search": "TranscriptSearch",
    "GET /v1/sessions/:sid/turns": "TurnList",
    "GET /v1/sessions/:sid/turns/:tid": "TurnRecord",
    "GET /v1/sessions/:sid/turns/:tid/attachments": "TurnAttachments",
    "GET /v1/sessions/:sid/turns/:tid/attachments/:aid/link": "TurnAttachmentLink",
    "GET /v1/sessions/:sid/turns/:tid/steps": "TurnSteps",
    "GET /v1/sessions/:sid/usage": "SessionUsage",
    "GET /v1/sessions/:sid/views/input/:view-id": "SdkInputWait",
    "GET /v1/sessions/:sid/views/live/:view-id": "AppView",
    "GET /v1/sessions/:sid/views/live/:view-id/events": "SdkViewEvents",
    "GET /v1/sessions/:sid/views/live/:view-id/log": "ViewLog",
    "GET /v1/sessions/:sid/views/live/:view-id/state": "SdkViewState",
    "GET /v1/sessions/:sid/views/live/:view-id/watch/:watch-id": "SdkViewWatchReply",
    "GET /v1/sessions/:sid/voice/live/:vid": "VoiceLiveSnapshot",
    "GET /v1/sessions/actions/search": "SessionSearch",
    "GET /v1/settings": "SettingsRead",
    "GET /v1/spaces": "SpacePage",
    "GET /v1/speech/jobs/:job-id": "VoiceJob",
    "GET /v1/speech/jobs/:job-id/events": "JobEventPayload",
    "GET /v1/speech/model": "VoiceModel",
    "GET /v1/speech/voices": "SpeechVoices",
    "GET /v1/state/:owner": "SdkStateEntries",
    "GET /v1/state/:owner/:key": "SdkStateEntry",
    "GET /v1/voice/jobs/:job-id": "VoiceJob",
    "GET /v1/voice/jobs/:job-id/events": "JobEventPayload",
    "GET /v1/voice/live/capabilities": "VoiceLiveCapabilities",
    "GET /v1/voice/model": "VoiceModel",
    "GET /v1/web/brand": "WebBrand",
    "PATCH /v1/apps/:view-id": "SdkViewStatus",
    "PATCH /v1/automations/:automation-id": "AutomationsAutomation",
    "PATCH /v1/projects/:pid": "Project",
    "PATCH /v1/projects/:pid/sessions": "ProjectSessionsMoved",
    "PATCH /v1/router": "RouterFleet",
    "PATCH /v1/sessions/:sid": "SessionRecord",
    "PATCH /v1/sessions/:sid/model": "SessionModelRecord",
    "PATCH /v1/sessions/:sid/turns/:tid": "TurnRecord",
    "PATCH /v1/sessions/:sid/views/live/:view-id": "SdkViewStatus",
    "PATCH /v1/settings": "Settings",
    "PATCH /v1/spaces/:gid": "SpaceRecord",
    "PATCH /v1/speech/voices/:voice-id": "SpeechVoice",
    "POST /v1/admin/drain": "GatewayDrain",
    "POST /v1/admin/stop": "GatewayStop",
    "POST /v1/apps": "AppDoorAnswer",
    "POST /v1/apps/:view-id/actions": "ViewOutcome",
    "POST /v1/apps/:view-id/archive": "AppDoorAnswer",
    "POST /v1/apps/:view-id/close": "SdkViewStatus",
    "POST /v1/apps/:view-id/reply": "AppDoorAnswer",
    "POST /v1/apps/:view-id/submission": "AppDoorAnswer",
    "POST /v1/apps/:view-id/validated": "AppDoorAnswer",
    "POST /v1/apps/:view-id/watch": "SdkViewWatchReply",
    "POST /v1/attach/:stream_id": "AttachResponse",
    "POST /v1/automations": "AutomationsAutomation",
    "POST /v1/automations/:automation-id/run": "AutomationsRun",
    "POST /v1/automations/:automation-id/secrets": "AutomationsSecretCreated",
    "POST /v1/clients": "ClientLease",
    "POST /v1/decisions/models/:model-ref/load": "DecisionModel",
    "POST /v1/devices": "DeviceRegistered",
    "POST /v1/devices/actions/test": "DeviceTest",
    "POST /v1/events": "SdkEventReceipt",
    "POST /v1/extensions/reload": "ExtensionReload",
    "POST /v1/fs/actions/mkdir": "FsEntry",
    "POST /v1/generate": "GenerationAnswer",
    "POST /v1/hooks/:automation-id": "AutomationsWebhookResult",
    "POST /v1/machines/order": "MachineOrder",
    "POST /v1/mcp/servers": "McpServer",
    "POST /v1/mcp/servers/:name/actions/enable": "McpServer",
    "POST /v1/mcp/servers/:name/actions/kill": "McpServer",
    "POST /v1/mcp/servers/:name/actions/start": "McpServer",
    "POST /v1/mcp/servers/:name/auth/cancel": "McpAuthCancelled",
    "POST /v1/mcp/servers/:name/auth/complete": "McpAuthFlow",
    "POST /v1/mcp/servers/:name/auth/logout": "McpTokenStatus",
    "POST /v1/mcp/servers/:name/auth/poll": "McpAuthFlow",
    "POST /v1/mcp/servers/:name/auth/start": "McpAuthFlow",
    "POST /v1/mcp/servers/actions/test": "McpTest",
    "POST /v1/notifications": "EmptyObject",
    "POST /v1/projects": "Project",
    "POST /v1/projects/actions/ensure": "Project",
    "POST /v1/providers": "RouterFleet",
    "POST /v1/providers/:provider-id/accounts": "ProviderAccount",
    "POST /v1/providers/:provider-id/accounts/:account-id/auth/cancel": "ProviderAuth",
    "POST /v1/providers/:provider-id/accounts/:account-id/auth/complete": "ProviderAuth",
    "POST /v1/providers/:provider-id/accounts/:account-id/auth/poll": "ProviderAuth",
    "POST /v1/providers/:provider-id/accounts/:account-id/auth/start": "ProviderAuth",
    "POST /v1/providers/:provider-id/accounts/:account-id/logout": "ProviderAuth",
    "POST /v1/providers/:provider-id/auth/cancel": "ProviderAuth",
    "POST /v1/providers/:provider-id/auth/complete": "ProviderAuth",
    "POST /v1/providers/:provider-id/auth/poll": "ProviderAuth",
    "POST /v1/providers/:provider-id/auth/start": "ProviderAuth",
    "POST /v1/providers/:provider-id/logout": "ProviderAuth",
    "POST /v1/providers/:provider-id/reset-credits/consume": "ProviderResetOutcome",
    "POST /v1/secrets/:name/reveal": "SdkSecretValue",
    "POST /v1/sessions": "SessionCreated",
    "POST /v1/sessions/:sid/agents": "AgentSpawned",
    "POST /v1/sessions/:sid/agents/answer": "AgentRecords",
    "POST /v1/sessions/:sid/agents/run": "SubagentTasks",
    "POST /v1/sessions/:sid/app-launchers": "SessionAppLaunched",
    "POST /v1/sessions/:sid/apps": "AppDoorAnswer",
    "POST /v1/sessions/:sid/attachments": "Upload",
    "POST /v1/sessions/:sid/cancel-current": "TurnCancel",
    "POST /v1/sessions/:sid/client-calls/:call_id/activity": "EmptyObject",
    "POST /v1/sessions/:sid/client-calls/:call_id/result": "EmptyObject",
    "POST /v1/sessions/:sid/council/changed": "CouncilWatchTask",
    "POST /v1/sessions/:sid/council/entries": "CouncilEntryRecord",
    "POST /v1/sessions/:sid/council/wake": "CouncilEntryRecord",
    "POST /v1/sessions/:sid/drain-queue": "TurnQueueStep",
    "POST /v1/sessions/:sid/forks": "SessionWrapped",
    "POST /v1/sessions/:sid/fs/actions/copy": "SdkFsCount",
    "POST /v1/sessions/:sid/fs/actions/exists": "SdkFsBoolean",
    "POST /v1/sessions/:sid/fs/actions/list": "SdkFsNames",
    "POST /v1/sessions/:sid/fs/actions/mkdir": "SdkFsBoolean",
    "POST /v1/sessions/:sid/fs/actions/move": "SdkNullValue",
    "POST /v1/sessions/:sid/fs/actions/open": "SessionFsOpen",
    "POST /v1/sessions/:sid/fs/actions/read": "SdkFsBytes",
    "POST /v1/sessions/:sid/fs/actions/read_text": "SdkFsText",
    "POST /v1/sessions/:sid/fs/actions/remove": "SdkFsBoolean",
    "POST /v1/sessions/:sid/fs/actions/stat": "SdkFsMetadata",
    "POST /v1/sessions/:sid/fs/actions/write": "SdkFsCount",
    "POST /v1/sessions/:sid/goal": "SessionGoal",
    "POST /v1/sessions/:sid/keybindings/run": "KeybindingRunResult",
    "POST /v1/sessions/:sid/mcp-apps/rpc": "McpAppRpcAnswer",
    "POST /v1/sessions/:sid/prompt-audit/accept": "PromptAuditAccept",
    "POST /v1/sessions/:sid/prompt-audit/auditor": "PromptAuditAuditor",
    "POST /v1/sessions/:sid/prompt-audit/decisions": "PromptAuditDecision",
    "POST /v1/sessions/:sid/prompt-audit/decisions/:id/resolve": "PromptAuditDecision",
    "POST /v1/sessions/:sid/prompt-audit/send": "PromptAuditSend",
    "POST /v1/sessions/:sid/queue/send-now": "QueueSendNow",
    "POST /v1/sessions/:sid/resources/stop": "SessionResourceStop",
    "POST /v1/sessions/:sid/resume-queue": "TurnQueueStep",
    "POST /v1/sessions/:sid/review": "ReviewSnapshot",
    "POST /v1/sessions/:sid/run": "SessionBlock",
    "POST /v1/sessions/:sid/shell": "SdkShell",
    "POST /v1/sessions/:sid/shell/:shell-id/input": "SdkShellIo",
    "POST /v1/sessions/:sid/shell/:shell-id/stop": "SdkShell",
    "POST /v1/sessions/:sid/speech": "VoiceJob",
    "POST /v1/sessions/:sid/tasks/:task-id/acknowledge": "TaskAcknowledgement",
    "POST /v1/sessions/:sid/tasks/:task-id/cancel": "TaskCancel",
    "POST /v1/sessions/:sid/turns": "TurnRecord",
    "POST /v1/sessions/:sid/turns/:tid/cancel": "TurnCancel",
    "POST /v1/sessions/:sid/views/:view-id/actions": "ViewOutcome",
    "POST /v1/sessions/:sid/views/input": "SdkInputCreated",
    "POST /v1/sessions/:sid/views/live": "SdkViewResult",
    "POST /v1/sessions/:sid/views/live/:view-id/archive": "AppDoorAnswer",
    "POST /v1/sessions/:sid/views/live/:view-id/close": "SdkViewStatus",
    "POST /v1/sessions/:sid/views/live/:view-id/reply": "AppDoorAnswer",
    "POST /v1/sessions/:sid/views/live/:view-id/submission": "AppDoorAnswer",
    "POST /v1/sessions/:sid/views/live/:view-id/validated": "AppDoorAnswer",
    "POST /v1/sessions/:sid/views/live/:view-id/watch": "SdkViewWatchReply",
    "POST /v1/sessions/:sid/voice": "VoiceJob",
    "POST /v1/sessions/:sid/voice/dictation": "DictationStart",
    "POST /v1/sessions/:sid/voice/live": "VoiceLiveStart",
    "POST /v1/sessions/actions/archive": "SessionArchive",
    "POST /v1/sessions/actions/import": "SessionRecord",
    "POST /v1/settings": "Setting",
    "POST /v1/settings/:id/preview": "SettingPreviewResult",
    "POST /v1/spaces": "SpaceRecord",
    "POST /v1/speech": "VoiceJob",
    "POST /v1/speech/model": "VoiceModel",
    "POST /v1/speech/voices": "SpeechVoice",
    "POST /v1/state/:owner/actions/clear": "SdkNullValue",
    "POST /v1/state/:owner/actions/pop": "SdkValue",
    "POST /v1/state/:owner/actions/update": "SdkNullValue",
    "POST /v1/systemone": "DecisionAnswer",
    "POST /v1/voice": "VoiceJob",
    "POST /v1/voice/model": "VoiceModel",
    "POST /v1/web/launches": "WebLaunch",
    "POST /v1/web/launches/redeem": "WebLaunchGrant",
    "PUT /v1/sessions/:sid/client-extensions": "EmptyObject",
    "PUT /v1/sessions/:sid/iterations/:iid/attachments/:idx/agent-note": "AgentNote",
    "PUT /v1/sessions/:sid/iterations/:iid/attachments/:idx/visualization": "VisualizationState",
    "PUT /v1/sessions/:sid/read": "SessionRead",
    "PUT /v1/sessions/:sid/secrets/:name": "SecretInfo",
    "PUT /v1/sessions/:sid/spaces/:gid": "SessionRecord",
    "PUT /v1/state/:owner/:key": "SdkNullValue",
    "PUT /v1/web/brand": "WebBrand",
}
"""The response type name of each `METHOD path`."""


if TYPE_CHECKING:
    from blockether.vis._backend._transport import Event
    from blockether.vis._backend._transport_types import ViewJournalEvent

    class BlockUpdatedEvent(Event):
        """An event of type `block.updated`."""

        type: Literal["block.updated"]
        seq: int
        turn_id: str
        data: BlockUpdatedData

    class ContextUpdatedEvent(Event):
        """An event of type `context.updated`."""

        type: Literal["context.updated"]
        seq: int
        data: ContextUpdatedData

    class EventElidedEvent(Event):
        """An event of type `event.elided`."""

        type: Literal["event.elided"]
        seq: int
        data: EventElidedData

    class ExtensionsReloadedEvent(Event):
        """An event of type `extensions.reloaded`."""

        type: Literal["extensions.reloaded"]
        seq: int
        data: ExtensionsReloadedData

    class NotificationEvent(Event):
        """An event of type `notification`."""

        type: Literal["notification"]
        seq: int
        data: NotificationData

    class ProviderLimitsChangedEvent(Event):
        """An event of type `provider.limits_changed`."""

        type: Literal["provider.limits_changed"]
        seq: int
        data: ProviderLimitsChangedData

    class QueuePausedEvent(Event):
        """An event of type `queue.paused`."""

        type: Literal["queue.paused"]
        seq: int
        data: QueuePausedData

    class QueueResumedEvent(Event):
        """An event of type `queue.resumed`."""

        type: Literal["queue.resumed"]
        seq: int
        data: QueueResumedData

    class SecretsStoredEvent(Event):
        """An event of type `secrets.stored`."""

        type: Literal["secrets.stored"]
        seq: int
        data: SecretsStoredData

    class SessionAgentNameUpdatedEvent(Event):
        """An event of type `session.agent_name_updated`."""

        type: Literal["session.agent_name_updated"]
        seq: int
        data: SessionAgentNameUpdatedData

    class SessionCreatedEvent(Event):
        """An event of type `session.created`."""

        type: Literal["session.created"]
        seq: int
        data: SessionCreatedData

    class SessionDeletedEvent(Event):
        """An event of type `session.deleted`."""

        type: Literal["session.deleted"]
        seq: int
        data: SessionDeletedData

    class SessionGoalUpdatedEvent(Event):
        """An event of type `session.goal_updated`."""

        type: Literal["session.goal_updated"]
        seq: int
        data: SessionGoalUpdatedData

    class SessionModelUpdatedEvent(Event):
        """An event of type `session.model_updated`."""

        type: Literal["session.model_updated"]
        seq: int
        data: SessionModelUpdatedData

    class SessionPromptSuggestedEvent(Event):
        """An event of type `session.prompt_suggested`."""

        type: Literal["session.prompt_suggested"]
        seq: int
        turn_id: str
        data: SessionPromptSuggestedData

    class SessionStatusEvent(Event):
        """An event of type `session.status`."""

        type: Literal["session.status"]
        seq: int
        data: SessionStatusData

    class SessionTeamUpdatedEvent(Event):
        """An event of type `session.team_updated`."""

        type: Literal["session.team_updated"]
        seq: int
        data: SessionTeamUpdatedData

    class SessionTitleUpdatedEvent(Event):
        """An event of type `session.title_updated`."""

        type: Literal["session.title_updated"]
        seq: int
        data: SessionTitleUpdatedData

    class SettingsChangedEvent(Event):
        """An event of type `settings.changed`."""

        type: Literal["settings.changed"]
        seq: int
        data: SettingsChangedData

    class SpeechCommittedEvent(Event):
        """An event of type `speech.committed`."""

        type: Literal["speech.committed"]
        seq: int
        turn_id: str
        data: SpeechCommittedData

    class SpeechInvalidatedEvent(Event):
        """An event of type `speech.invalidated`."""

        type: Literal["speech.invalidated"]
        seq: int
        turn_id: str
        data: SpeechInvalidatedData

    class StepTextEvent(Event):
        """An event of type `step.text`."""

        type: Literal["step.text"]
        seq: int
        turn_id: str
        data: StepTextData

    class StepUpdatedEvent(Event):
        """An event of type `step.updated`."""

        type: Literal["step.updated"]
        seq: int
        turn_id: str
        data: StepUpdatedData

    class SubscriptionReadyEvent(Event):
        """An event of type `subscription.ready`."""

        type: Literal["subscription.ready"]
        cursor: int
        data: SubscriptionReadyData

    class TaskEndedEvent(Event):
        """An event of type `task.ended`."""

        type: Literal["task.ended"]
        seq: int
        data: TaskEndedData

    class TaskStartedEvent(Event):
        """An event of type `task.started`."""

        type: Literal["task.started"]
        seq: int
        data: TaskStartedData

    class TaskUpdatedEvent(Event):
        """An event of type `task.updated`."""

        type: Literal["task.updated"]
        seq: int
        data: TaskUpdatedData

    class TurnAttachmentUpdatedEvent(Event):
        """An event of type `turn.attachment_updated`."""

        type: Literal["turn.attachment_updated"]
        seq: int
        turn_id: str
        data: TurnAttachmentUpdatedData

    class TurnCancelledEvent(Event):
        """An event of type `turn.cancelled`."""

        type: Literal["turn.cancelled"]
        seq: int
        turn_id: str
        data: TurnCancelledData

    class TurnCompletedEvent(Event):
        """An event of type `turn.completed`."""

        type: Literal["turn.completed"]
        seq: int
        turn_id: str
        data: TurnCompletedData

    class TurnFailedEvent(Event):
        """An event of type `turn.failed`."""

        type: Literal["turn.failed"]
        seq: int
        turn_id: str
        data: TurnFailedData

    class TurnInterruptedEvent(Event):
        """An event of type `turn.interrupted`."""

        type: Literal["turn.interrupted"]
        seq: int
        turn_id: str
        data: TurnInterruptedData

    class TurnProgressEvent(Event):
        """An event of type `turn.progress`."""

        type: Literal["turn.progress"]
        seq: int
        turn_id: str
        data: TurnProgressData

    class TurnQueuedEvent(Event):
        """An event of type `turn.queued`."""

        type: Literal["turn.queued"]
        seq: int
        turn_id: str
        data: TurnQueuedData

    class TurnQueuedDeletedEvent(Event):
        """An event of type `turn.queued.deleted`."""

        type: Literal["turn.queued.deleted"]
        seq: int
        turn_id: str
        data: TurnQueuedDeletedData

    class TurnQueuedDrainedEvent(Event):
        """An event of type `turn.queued.drained`."""

        type: Literal["turn.queued.drained"]
        seq: int
        turn_id: str
        data: TurnQueuedDrainedData

    class TurnQueuedMovedEvent(Event):
        """An event of type `turn.queued.moved`."""

        type: Literal["turn.queued.moved"]
        seq: int
        turn_id: str
        data: TurnQueuedMovedData

    class TurnQueuedSentEvent(Event):
        """An event of type `turn.queued.sent`."""

        type: Literal["turn.queued.sent"]
        seq: int
        turn_id: str
        data: TurnQueuedSentData

    class TurnQueuedUpdatedEvent(Event):
        """An event of type `turn.queued.updated`."""

        type: Literal["turn.queued.updated"]
        seq: int
        turn_id: str
        data: TurnQueuedUpdatedData

    class TurnStartedEvent(Event):
        """An event of type `turn.started`."""

        type: Literal["turn.started"]
        seq: int
        turn_id: str
        data: TurnStartedData

    class ViewCloseEvent(Event):
        """An event of type `view.close`."""

        type: Literal["view.close"]
        seq: int
        data: ViewCloseData
        view: ViewJournalEvent

    class ViewOpenEvent(Event):
        """An event of type `view.open`."""

        type: Literal["view.open"]
        seq: int
        data: ViewOpenData
        view: ViewJournalEvent

    class ViewPatchEvent(Event):
        """An event of type `view.patch`."""

        type: Literal["view.patch"]
        seq: int
        data: ViewPatchData
        view: ViewJournalEvent

    class VoiceAdmissionEvent(Event):
        """An event of type `voice.admission`."""

        type: Literal["voice.admission"]
        seq: int
        data: VoiceAdmissionData

    class VoiceInputOverflowEvent(Event):
        """An event of type `voice.input_overflow`."""

        type: Literal["voice.input_overflow"]
        seq: int
        data: VoiceInputOverflowData

    class VoicePlaybackEvent(Event):
        """An event of type `voice.playback`."""

        type: Literal["voice.playback"]
        seq: int
        turn_id: str
        data: VoicePlaybackData

    class VoiceSpeechEvent(Event):
        """An event of type `voice.speech`."""

        type: Literal["voice.speech"]
        seq: int
        turn_id: str
        data: VoiceSpeechData

    class VoiceUtteranceEvent(Event):
        """An event of type `voice.utterance`."""

        type: Literal["voice.utterance"]
        seq: int
        data: VoiceUtteranceData

    StreamEvent: TypeAlias = (
        BlockUpdatedEvent
        | ContextUpdatedEvent
        | EventElidedEvent
        | ExtensionsReloadedEvent
        | NotificationEvent
        | ProviderLimitsChangedEvent
        | QueuePausedEvent
        | QueueResumedEvent
        | SecretsStoredEvent
        | SessionAgentNameUpdatedEvent
        | SessionCreatedEvent
        | SessionDeletedEvent
        | SessionGoalUpdatedEvent
        | SessionModelUpdatedEvent
        | SessionPromptSuggestedEvent
        | SessionStatusEvent
        | SessionTeamUpdatedEvent
        | SessionTitleUpdatedEvent
        | SettingsChangedEvent
        | SpeechCommittedEvent
        | SpeechInvalidatedEvent
        | StepTextEvent
        | StepUpdatedEvent
        | SubscriptionReadyEvent
        | TaskEndedEvent
        | TaskStartedEvent
        | TaskUpdatedEvent
        | TurnAttachmentUpdatedEvent
        | TurnCancelledEvent
        | TurnCompletedEvent
        | TurnFailedEvent
        | TurnInterruptedEvent
        | TurnProgressEvent
        | TurnQueuedEvent
        | TurnQueuedDeletedEvent
        | TurnQueuedDrainedEvent
        | TurnQueuedMovedEvent
        | TurnQueuedSentEvent
        | TurnQueuedUpdatedEvent
        | TurnStartedEvent
        | ViewCloseEvent
        | ViewOpenEvent
        | ViewPatchEvent
        | VoiceAdmissionEvent
        | VoiceInputOverflowEvent
        | VoicePlaybackEvent
        | VoiceSpeechEvent
        | VoiceUtteranceEvent
    )
    """An event of a session stream. Check `type` to narrow `data`."""
