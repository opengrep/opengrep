import pkg.lib
from pkg.lib import Client


def go(client: pkg.lib.Client):
    client.send(source())
