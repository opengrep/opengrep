import dark from '../themes/dark/default.js'
import light from '../themes/light/default.js'
import foo from './pkg'
import cp from 'node:child_process'

// ok: useless-ternary-default-import
const distinct = isDark ? dark : light
// ruleid: useless-ternary-default-import
const same = isDark ? dark : dark
// ok: qualified-call-default-import
foo('y')
// ruleid: qualified-call-default-import
cp.exec('y')
