from blockether.vis import Plugin
from greetings import Greetings

ext = Plugin()
ext.expose(Greetings(), name="greetings")
