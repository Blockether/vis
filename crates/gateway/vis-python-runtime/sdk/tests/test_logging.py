import logging

from blockether.vis import _binding, _logging


class _Backend:
    def __init__(self):
        self.logs = []

    def log(self, level, message, owner):
        self.logs.append((level, message, owner))


def test_a_bound_log_reaches_the_host_and_takes_no_lock():
    backend = _Backend()
    handler = _logging._VisHandler()
    assert handler.lock is None
    logger = logging.getLogger("vis-sdk-logging-test")
    logger.addHandler(handler)
    logger.setLevel(logging.INFO)
    try:
        with _binding.bind(_binding.Binding(backend, "host", "fixture", None)):
            logger.info("classpath resolution started")
        logger.info("no binding, no host log")
    finally:
        logger.removeHandler(handler)
    assert backend.logs == [("info", "classpath resolution started", "fixture")]


def test_a_filter_can_drop_or_replace_a_record():
    backend = _Backend()
    handler = _logging._VisHandler()
    handler.addFilter(lambda record: "drop" not in record.getMessage())
    record = logging.LogRecord("x", logging.INFO, __file__, 1, "drop me", None, None)
    with _binding.bind(_binding.Binding(backend, "host", "fixture", None)):
        assert not handler.handle(record)
    assert backend.logs == []
