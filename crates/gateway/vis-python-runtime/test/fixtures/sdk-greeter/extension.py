from blockether.vis import Extension
from greetings import Greetings

ext = Extension()
ext.expose(Greetings(), name="greetings")
