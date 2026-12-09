from flask_migrate import MigrateCommand

# ok: imported-qualifier-binds-last
# ruleid: imported-qualifier-binds-qualifier
@MigrateCommand.command
def create():
    pass
