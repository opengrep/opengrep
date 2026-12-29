import { exec } from 'node:child_process'
import { exec as execAliased } from 'node:child_process'
import * as cpNamespace from 'node:child_process'
import cpEquals = require('node:child_process')
import cpDefault from 'node:child_process'
import cpDefaultBare from 'child_process'
const cpRequired = require('node:child_process')
const { exec: execDestructured } = require('node:child_process')
import { exec as execOtherScheme } from 'zzz:child_process'
import { exec as execOtherModule } from 'node:fs'
const cpRelative = require('./vendor/child_process')
const { exec: execLocal } = require('./child_process')
const { exec: execSubpath } = require('somepkg/child_process')

// ruleid: import-node-scheme
exec('ls')
// ruleid: import-node-scheme
execAliased('ls')
// ruleid: import-node-scheme
cpNamespace.exec('ls')
// ruleid: import-node-scheme
cpEquals.exec('ls')
// ruleid: import-node-scheme
cpDefault.exec('ls')
// ruleid: import-node-scheme
cpDefaultBare.exec('ls')
// ruleid: import-node-scheme
cpRequired.exec('ls')
// ruleid: import-node-scheme
execDestructured('ls')
// ok: import-node-scheme
execOtherScheme('ls')
// ok: import-node-scheme
execOtherModule('ls')
// ok: import-node-scheme
cpRelative.exec('ls')
// ok: import-node-scheme
execLocal('ls')
// ok: import-node-scheme
execSubpath('ls')
