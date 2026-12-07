from blockether.vis import Extension


class Py:
    def shout_text(self, text, mark="!"):
        return text.upper() + mark

    def count_words(self, text):
        return len(text.split())


ext = Extension()
ext.expose(Py(), name="py")
