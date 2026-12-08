"""Small examples for editing."""

READY = "READY"


class Counter:
    """Keep a list of named values."""

    def __init__(self):
        self.values = {"lower": [1, 2], "UPPER": [3]}

    def describe(self, name):
        values = self.values.get(name, [])
        if values:
            return (READY, name, sum(values))
        return ("empty", name, 0)


# Half-written edits below.
def unfinished():
    values = [1, 2
    return "stray
