module Main (main) where

import Test.Tasty (defaultMain, testGroup)

import LarpTools.CliTest qualified
import LarpTools.ColourTest qualified
import LarpTools.CommentTest qualified
import LarpTools.Config.TokenTest qualified
import LarpTools.ConfigTest qualified
import LarpTools.CpuTest qualified
import LarpTools.DoctorTest qualified
import LarpTools.Forge.EffectsTest qualified
import LarpTools.Forge.GitHubEffectsTest qualified
import LarpTools.Forge.GitHubHttpTest qualified
import LarpTools.Forge.GitHubWireTest qualified
import LarpTools.Forge.Http.RetryTest qualified
import LarpTools.Forge.Http.StatusTest qualified
import LarpTools.Forge.Http.TransportTest qualified
import LarpTools.Forge.HttpTest qualified
import LarpTools.Forge.WireTest qualified
import LarpTools.GitTest qualified
import LarpTools.InputTest qualified
import LarpTools.Mutate.PlanTest qualified
import LarpTools.Mutate.PlansTest qualified
import LarpTools.Mutate.VerdictTest qualified
import LarpTools.MutateTest qualified
import LarpTools.PlayLog.LineTest qualified
import LarpTools.PlayLog.RemovalTest qualified
import LarpTools.PlayLogTest qualified
import LarpTools.Publish.ChangesTest qualified
import LarpTools.Publish.GoldenTest qualified
import LarpTools.Publish.MarkupTest qualified
import LarpTools.Publish.NotesTest qualified
import LarpTools.Publish.PlayListTest qualified
import LarpTools.Publish.StepsTest qualified
import LarpTools.Publish.TesterTest qualified
import LarpTools.PublishTest qualified
import LarpTools.Pull.DraftTest qualified
import LarpTools.Pull.OpenTest qualified
import LarpTools.Release.ChecksumTest qualified
import LarpTools.Release.FetchBaseTest qualified
import LarpTools.Release.PublishTest qualified
import LarpTools.Release.SpecTest qualified
import LarpTools.Review.DiffTest qualified
import LarpTools.Review.PostTest qualified
import LarpTools.Review.RequestTest qualified
import LarpTools.Review.WrapTest qualified
import LarpTools.Shader.AdapterTest qualified
import LarpTools.Shader.InfoTest qualified
import LarpTools.Shader.ProtocolTest qualified
import LarpTools.Shader.RenderTest qualified
import LarpTools.Shader.SettingsTest qualified
import LarpTools.TestBuildsTest qualified
import LarpTools.WatchTest qualified
import ModuleRulesTest qualified


main :: IO ()
main =
    defaultMain $
        testGroup
            "larp-tools"
            [ ModuleRulesTest.tests
            , LarpTools.ConfigTest.tests
            , LarpTools.InputTest.tests
            , LarpTools.Config.TokenTest.tests
            , LarpTools.CliTest.tests
            , LarpTools.ColourTest.tests
            , LarpTools.Forge.WireTest.tests
            , LarpTools.Forge.Http.StatusTest.tests
            , LarpTools.Forge.Http.RetryTest.tests
            , LarpTools.Forge.Http.TransportTest.tests
            , LarpTools.Forge.HttpTest.tests
            , LarpTools.Forge.GitHubHttpTest.tests
            , LarpTools.Forge.GitHubWireTest.tests
            , LarpTools.Forge.GitHubEffectsTest.tests
            , LarpTools.Forge.EffectsTest.tests
            , LarpTools.DoctorTest.tests
            , LarpTools.WatchTest.tests
            , LarpTools.Review.DiffTest.tests
            , LarpTools.Review.PostTest.tests
            , LarpTools.Review.WrapTest.tests
            , LarpTools.Pull.DraftTest.tests
            , LarpTools.Pull.OpenTest.tests
            , LarpTools.CommentTest.tests
            , LarpTools.Review.RequestTest.tests
            , LarpTools.GitTest.tests
            , LarpTools.Release.SpecTest.tests
            , LarpTools.Release.ChecksumTest.tests
            , LarpTools.Release.FetchBaseTest.tests
            , LarpTools.Release.PublishTest.tests
            , LarpTools.Publish.MarkupTest.tests
            , LarpTools.Publish.NotesTest.tests
            , LarpTools.Publish.GoldenTest.tests
            , LarpTools.Publish.PlayListTest.tests
            , LarpTools.Publish.ChangesTest.tests
            , LarpTools.PublishTest.tests
            , LarpTools.Publish.StepsTest.tests
            , LarpTools.Publish.TesterTest.tests
            , LarpTools.TestBuildsTest.tests
            , LarpTools.Mutate.PlanTest.tests
            , LarpTools.Mutate.PlansTest.tests
            , LarpTools.Mutate.VerdictTest.tests
            , LarpTools.MutateTest.tests
            , LarpTools.PlayLog.LineTest.tests
            , LarpTools.PlayLog.RemovalTest.tests
            , LarpTools.PlayLogTest.tests
            , LarpTools.CpuTest.tests
            , LarpTools.Shader.SettingsTest.tests
            , LarpTools.Shader.ProtocolTest.tests
            , LarpTools.Shader.InfoTest.tests
            , LarpTools.Shader.RenderTest.tests
            , LarpTools.Shader.AdapterTest.tests
            ]
