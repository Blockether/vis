const { getDefaultConfig } = require('expo/metro-config');
const path = require('path');

const config = getDefaultConfig(__dirname);
// Let Metro read the package in the parent folder.
config.watchFolders = [path.resolve(__dirname, '..')];
config.resolver.assetExts.push('wav');

module.exports = config;
