module Flora.TemplateSpec where

import Distribution.Version qualified as Version
import RequireCallStack

import Flora.Model.Package.Types
import Flora.TestUtils
import FloraWeb.Links qualified as Links

spec :: RequireCallStack => TestEff TestTree
spec =
  testThese
    "templates"
    [ testThis "Generate a link to a package + version" testGenerateVersionedPackageLink
    , testThis "Generate a link to a namespace" testGenerateNamespaceLink
    ]

testGenerateVersionedPackageLink :: RequireCallStack => TestEff ()
testGenerateVersionedPackageLink = do
  let namespace = Namespace "local-hackage"
  let packageName = PackageName "base"
  let version = Version.mkVersion [4, 16, 1, 0]
  let generatedLink = Links.renderLink $ Links.packageVersionLink namespace packageName version
  assertEqual_ "/packages/@local-hackage/base/4.16.1.0" generatedLink

testGenerateNamespaceLink :: RequireCallStack => TestEff ()
testGenerateNamespaceLink = do
  let namespace = Namespace "local-hackage"
  let generatedLink = Links.renderLink $ Links.namespaceLink namespace 2
  assertEqual_ "/packages/@local-hackage?page=2" generatedLink
