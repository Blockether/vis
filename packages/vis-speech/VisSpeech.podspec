require 'json'

package = JSON.parse(File.read(File.join(__dir__, 'package.json')))

Pod::Spec.new do |s|
  s.name = 'VisSpeech'
  s.version = package['version']
  s.summary = package['description']
  s.license = package['license']
  s.author = package['author']
  s.homepage = package['homepage']
  s.source = { git: 'https://github.com/Blockether/vis.git' }
  s.platform = :ios, '16.4'
  s.swift_version = '5.9'
  s.static_framework = true

  s.dependency 'ExpoModulesCore'
  s.source_files = 'ios/*.swift'
  s.vendored_frameworks = 'ios/VisTranscribe.xcframework'
  # The app must contain the licenses and the model list.
  s.resources = 'resources/*'
  s.pod_target_xcconfig = { 'DEFINES_MODULE' => 'YES' }
end
