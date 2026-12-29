class Client:
    def send(self, value):
        # ruleid: receiver-annotated-with-member
        sink(value)


class Other:
    def send(self, value):
        # ok: receiver-annotated-with-member
        sink(value)
