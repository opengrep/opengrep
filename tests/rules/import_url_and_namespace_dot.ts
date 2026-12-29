import { sign } from 'https://esm.sh/jsonwebtoken'
import * as jwt from 'https://esm.sh/jsonwebtoken'
import { sign as signDeno } from 'https://deno.land/x/lib/jsonwebtoken.ts'
import { sign as signJsr } from 'jsr:@scope/jsonwebtoken'
import * as userActions from './user.actions'
import * as userSelectors from './user.selectors'
import * as fsMock from './fs.mock'
import * as fsReal from 'node:fs'

// ruleid: url-import-jsonwebtoken
sign(payload)
// ruleid: url-import-jsonwebtoken
jwt.sign(payload)
// ruleid: url-import-jsonwebtoken
signDeno(payload)
// ruleid: url-import-jsonwebtoken
signJsr(payload)

// ok: namespace-distinct-ternary
const t1 = cond ? userActions : userSelectors
// ruleid: namespace-distinct-ternary
const t2 = cond ? userActions : userActions

// ok: namespace-distinct-call
foo(userActions, userSelectors)
// ruleid: namespace-distinct-call
foo(userActions, userActions)

// ok: namespace-fs-read
fsMock.readFile(p)
// ruleid: namespace-fs-read
fsReal.readFile(p)
