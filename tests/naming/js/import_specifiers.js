import { f as relativePath } from './lib/util'
import { f as relativeSourceExtension } from './lib/util.mjs'
import { f as relativeOtherExtension } from './foo.service'
import { f as userModel } from './user.model'
import { f as normalisedParent } from './a/../b'
import { f as parentPath } from '../x/y'
import { f as extensionOnly } from './.ts'
import { f as unicodePath } from './λ/α.js'
import { f as unicodeNonScheme } from 'δ:foo'
import { f as dottedPackage } from 'lodash.merge'
import { f as packageWithSourceExtension } from 'highlight.js'
import { Chart as chartJs } from 'chart.js'
import { Server as socketIo } from 'socket.io'
import { f as packageSubpathFile } from 'pkg/dist/util.js'
import { f as scopedPackage } from '@actions/core'
import { f as scopedPackageSubpath } from '@scope/pkg/sub'
import { f as aliasAtPath } from '@/lib/util'
import { f as builtinSubpath } from 'node:fs/promises'
import { f as schemeOnlyBuiltin } from 'node:sqlite'
import { f as emptyBuiltin } from 'node:'
import { f as npmPackage } from 'npm:lodash@4/fp'
import { f as scopedNpmPackage } from 'npm:@s/p@1'
import { f as httpsUrl } from 'https://esm.sh/child_process'
import { f as jsrUrl } from 'jsr:@std/path'
import { f as otherScheme } from 'zzz:child_process'
import { f as percentEncodedScheme } from 'n%6fde:fs'
import * as namespaceDottedActions from './user.actions'
import * as namespaceDottedSelectors from './user.selectors'
import * as namespaceUrl from 'https://esm.sh/jsonwebtoken'
export { f as reexported } from './r'
export * as reexportedNamespace from './r'
import defaultBuiltin from 'node:fs'
import defaultBareBuiltin from 'child_process'
import defaultNodeOnlyTest from 'node:test'
import defaultBareTest from 'test'
import defaultPackage from 'pkg'
const { exec: requireRelativeBuiltin } = require('./child_process')
const { exec: requireNodeBuiltin } = require('node:child_process')
const { backup: requireSchemeOnlyBuiltin } = require('node:sqlite')

relativePath()
relativeSourceExtension()
relativeOtherExtension()
userModel()
normalisedParent()
parentPath()
extensionOnly()
unicodePath()
unicodeNonScheme()
dottedPackage()
packageWithSourceExtension()
chartJs()
socketIo()
packageSubpathFile()
scopedPackage()
scopedPackageSubpath()
aliasAtPath()
builtinSubpath()
schemeOnlyBuiltin()
emptyBuiltin()
npmPackage()
scopedNpmPackage()
httpsUrl()
jsrUrl()
otherScheme()
percentEncodedScheme()
namespaceDottedActions()
namespaceDottedSelectors()
namespaceUrl()
reexported()
reexportedNamespace()
defaultBuiltin()
defaultBareBuiltin()
defaultNodeOnlyTest()
defaultBareTest()
defaultPackage()
requireRelativeBuiltin()
requireNodeBuiltin()
requireSchemeOnlyBuiltin()
