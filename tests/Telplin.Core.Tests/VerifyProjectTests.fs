module Telplin.Core.Tests.VerifyProjectTests

open System.IO
open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.Text
open NUnit.Framework
open Telplin.Core
open Telplin.Core.Tests.TestHelper

/// A signature that hides a binding makes the compiler report it as unused (FS1182). A project
/// that promotes that warning to an error must still pass the check: the code compiled before.
[<Test>]
let ``unused binding promoted to an error by the project does not fail the check`` () =
    let implementationPath =
        Path.Combine (Path.GetTempPath (), $"%s{Path.GetRandomFileName ()}.fs")

    File.WriteAllText (
        implementationPath,
        """
module A

let hidden (x: int) = x + 1
let visible (x: int) = x - 1
"""
    )

    let options =
        { options with
            SourceFiles = [| implementationPath |]
            OtherOptions = Array.append options.OtherOptions [| "--warnon:1182" ; "--warnaserror:1182" |]
        }

    try
        let diagnostics =
            TypedTree.Resolver.typeCheckProjectWithSignatures
                options
                [
                    implementationPath,
                    """
module A

val visible: x: int -> int
"""
                ]

        Assert.That (diagnostics, Is.Empty, sprintf "%A" diagnostics)
    finally
        File.Delete implementationPath

/// Keep the same file name when generating and checking the signature, as the module name depends on it.
let private assertApplicationSignature fileName (implementation : string) expectedSignature =
    let directory = Directory.CreateTempSubdirectory ()
    let path = Path.Combine (directory.FullName, fileName)

    let options =
        { options with
            SourceFiles = [| path |]
            OtherOptions =
                options.OtherOptions
                |> Array.map (fun arg -> if arg = "--target:library" then "--target:exe" else arg)
        }

    try
        File.WriteAllText (path, implementation)

        let resolver =
            TypedTree.Resolver.mkResolverFor
                (FSharpChecker.Create (useTransparentCompiler = true))
                path
                (SourceText.ofString implementation)
                options
                false
                TypedTree.Resolver.keepEveryBinding

        let signature = UntypedTree.Writer.mkSignature resolver implementation
        Assert.That (signature.Errors, Is.Empty)

        let diagnostics =
            TypedTree.Resolver.typeCheckProjectWithSignatures options [ path, signature.Code ]

        Assert.That (diagnostics, Is.Empty, sprintf "%A" diagnostics)
        shouldEqualWithPrepend expectedSignature signature.Code
    finally
        File.Delete path
        directory.Delete ()

[<TestCase("program.fs", "Program")>]
[<TestCase("my-app.fs", "``My-app``")>]
[<TestCase("app.entry.fs", "App.entry")>]
[<TestCase("my.type.fs", "My.``type``")>]
[<TestCase("_.fs", "``_``")>]
let ``the signature of an application's last file names its implicit module, 393`` fileName moduleName =
    assertApplicationSignature
        fileName
        "[<EntryPoint>]\nlet main _ = 0"
        $"""
module %s{moduleName}

[<EntryPoint>]
val main: string array -> int
"""

[<Test>]
let ``an implicit module keeps its inferred Extension attribute, 393`` () =
    assertApplicationSignature
        "Program.fs"
        """
open System.Runtime.CompilerServices

[<Extension>]
let plusOne (x: int) = x + 1
"""
        """
[<System.Runtime.CompilerServices.Extension>]
module Program

open System.Runtime.CompilerServices

[<Extension>]
val plusOne: x: int -> int
"""

[<Test>]
let ``an interpolated string with several format specifiers type checks, 409`` () =
    assertSignature
        "
module Lib

let f (b: int) : string = $\"%04d{b}: %d{b}\"
"
        "
module Lib

val f: b: int -> string
"
