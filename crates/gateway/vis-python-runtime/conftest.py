"""The number of test workers for `-n auto` in this folder."""


def pytest_xdist_auto_num_workers(config):
    """Use 4 workers: many sessions run at once. Named tests alone start none."""
    names = config.args
    return 0 if names and all("::" in name for name in names) else 4
