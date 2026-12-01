class K:
    def read_alias(self):
        v = self.cfg
        return v.a


def other_field_tainted(C):
    k = K()
    k.cfg = C()
    k.cfg.b = source()
    # ok: this-property-alias-read
    sink(k.read_alias())


def field_tainted(C):
    k = K()
    k.cfg = C()
    k.cfg.a = source()
    # ruleid: this-property-alias-read
    sink(k.read_alias())
