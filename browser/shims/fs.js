/**
 * Virtual, in-memory file system for the browser build.
 *
 * VeLisp only needs files for `load`, `open`, `read-line` and the
 * `vl-file-*` helpers. The generated accessors themselves are pure
 * AutoLISP. The kernel and the standard library are embedded in the
 * bundle and exposed through this small virtual FS.
 */

import LIB_FILES from '../generated/lib-files.js'

const files = new Map(Object.entries(LIB_FILES))
const directories = new Set(['/', '/lib', '/lib/kernel', '/lib/velisp'])
const handles = new Map()
let nextFd = 3

const PACKAGE_JSON = JSON.stringify({name: 'VeLisp', version: '0.8.0'})

files.set('/package.json', PACKAGE_JSON)

function key(path) {
  const value = String(path).replace(/\\/g, '/').replace(/\/+/g, '/')
  return value.length > 1 ? value.replace(/\/$/, '') : value
}

function missing(path) {
  const error = new Error(`ENOENT: no such file or directory, open '${path}'`)
  error.code = 'ENOENT'
  return error
}

function ensureDirectory(path) {
  const parts = key(path).split('/').filter(Boolean)
  let current = ''
  for (const part of parts) {
    current += `/${part}`
    directories.add(current)
  }
}

export function readFileSync(path, encoding) {
  const name = key(path)
  if (files.has(name)) {
    return encoding ? files.get(name) : Buffer.from(files.get(name), 'utf8')
  }
  if (name.endsWith('/package.json')) {
    return encoding ? PACKAGE_JSON : Buffer.from(PACKAGE_JSON, 'utf8')
  }
  throw missing(name)
}

export function writeFileSync(path, data) {
  const name = key(path)
  files.set(name, String(data))
  ensureDirectory(name.slice(0, name.lastIndexOf('/')) || '/')
}

export function existsSync(path) {
  const name = key(path)
  return files.has(name) || directories.has(name) || name.endsWith('/package.json')
}

export function statSync(path) {
  const name = key(path)
  if (directories.has(name)) {
    return {
      isDirectory: () => true,
      isFile: () => false,
      size: 0,
      mtime: new Date(0),
      mtimeMs: 0,
    }
  }
  if (!files.has(name) && !name.endsWith('/package.json')) {
    throw missing(name)
  }
  const content = files.get(name) ?? PACKAGE_JSON
  return {
    isDirectory: () => false,
    isFile: () => true,
    size: content.length,
    mtime: new Date(0),
    mtimeMs: 0,
  }
}

export function readdirSync(path) {
  const name = key(path)
  if (!directories.has(name)) {
    throw missing(name)
  }
  const prefix = name === '/' ? '/' : `${name}/`
  const entries = new Set()
  for (const file of files.keys()) {
    if (file.startsWith(prefix)) {
      entries.add(file.slice(prefix.length).split('/')[0])
    }
  }
  return [...entries]
}

export function mkdirSync(path) {
  ensureDirectory(path)
}

export function rmdirSync(path) {
  directories.delete(key(path))
}

export function rmSync(path) {
  const name = key(path)
  files.delete(name)
  directories.delete(name)
}

export function unlinkSync(path) {
  files.delete(key(path))
}

export function renameSync(from, to) {
  const content = files.get(key(from))
  if (content === undefined) {
    throw missing(key(from))
  }
  files.delete(key(from))
  files.set(key(to), content)
}

export function copyFileSync(from, to) {
  const content = files.get(key(from))
  if (content === undefined) {
    throw missing(key(from))
  }
  files.set(key(to), content)
}

export function realpathSync(path) {
  return key(path)
}

export function openSync(path, mode) {
  const name = key(path)
  const fd = nextFd++
  const content = files.get(name) ?? ''
  handles.set(fd, {
    name,
    mode: String(mode),
    data: Buffer.from(content, 'utf8'),
    position: 0,
  })
  return fd
}

export function closeSync(fd) {
  handles.delete(fd)
}

export function readSync(fd, buffer, offset, length) {
  const handle = handles.get(fd)
  if (!handle) {
    return 0
  }
  const slice = handle.data.subarray(handle.position, handle.position + length)
  slice.copy(buffer, offset)
  handle.position += slice.length
  return slice.length
}

function writeStream(fd, buffer, offset, length) {
  let text
  if (typeof buffer === 'string') {
    text = buffer
  } else {
    const start = offset ?? 0
    const end = length == null ? buffer.length : start + length
    text = buffer.subarray(start, end).toString('utf8')
  }
  const key = fd === 1 ? '__velisp_stdout' : '__velisp_stderr'
  globalThis[key] = (globalThis[key] || '') + text
  return typeof buffer === 'string' ? buffer.length : (length ?? buffer.length)
}

export function writeSync(fd, buffer, offset, length) {
  if (fd === 1 || fd === 2) {
    return writeStream(fd, buffer, offset, length)
  }
  const handle = handles.get(fd)
  if (handle) {
    handle.data = Buffer.concat([
      handle.data,
      buffer.subarray(offset, offset + length),
    ])
  }
  return length
}

export function createReadStream() {
  throw new Error('fs.createReadStream is not available in the browser')
}

export const constants = {
  F_OK: 0,
  R_OK: 4,
  W_OK: 2,
  X_OK: 1,
}

export class Dirent {
  constructor(name) {
    this.name = name
  }

  isFile() {
    return true
  }

  isDirectory() {
    return false
  }
}

export const promises = {}

export default {
  readFileSync,
  writeFileSync,
  existsSync,
  statSync,
  readdirSync,
  mkdirSync,
  rmdirSync,
  rmSync,
  unlinkSync,
  renameSync,
  copyFileSync,
  realpathSync,
  openSync,
  closeSync,
  readSync,
  writeSync,
  createReadStream,
  constants,
  Dirent,
  promises,
}
