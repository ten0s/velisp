/**
 * Browser prelude.
 *
 * VeSysInfo reads process.platform and fs.readFileSync at module load time,
 * so these globals must exist before the rest of VeLisp is evaluated.
 */

import {Buffer} from 'buffer'
import process from './process.js'

globalThis.Buffer = globalThis.Buffer || Buffer
globalThis.process = globalThis.process || process
