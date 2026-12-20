'use strict';

// Runs before the web client's script. A browser hands a dropped file over as
// contents only; inside the desktop app the file has a path on this machine,
// and opening it by that path edits the file itself rather than a copy.
const { contextBridge, webUtils } = require('electron');

contextBridge.exposeInMainWorld('freshDesktop', {
  pathForFile: (file) => {
    try {
      return webUtils.getPathForFile(file) || null;
    } catch {
      return null;
    }
  },
});
