open System
open System.Diagnostics
open System.IO
open System.IO.Compression
open System.Security.Cryptography
open System.Text
open System.Text.Json
open System.Xml.Linq

// dotnet fsi scripts/PublishLocal.fsx -- --preflight (read-only)
// dotnet fsi scripts/PublishLocal.fsx -- --publish
// Only the existing filesystem feed is used; no source registration or public push.
type SourceFile = { Path: string; Sha256: string }

type ReleaseManifest =
    { SchemaVersion: int
      PackageId: string
      PackageVersion: string
      CreatedUtc: string
      RepositoryCommit: string
      RepositoryBranch: string
      RepositoryWorkingTreeDirty: bool
      SourceFingerprint: string
      SourceFiles: SourceFile array
      PackageSha256: string
      AssemblySha256: string
      TargetFramework: string
      TestsPassed: bool
      TestResultPath: string
      TestResultSha256: string
      FeedPath: string }

let arguments = fsi.CommandLineArgs |> Array.skip 1 |> Array.filter ((<>) "--")
let repository = Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, ".."))
let coreProject = Path.Combine(repository, "FsCgp", "FsCgp.fsproj")
let testProject = Path.Combine(repository, "FsCgp.Tests", "FsCgp.Tests.fsproj")
let feedPath = Path.GetFullPath "E:\\s\\nuget_local"
let expectedVersion = "4.1.0-local.activecache.1"
let packageName = $"FsCgp.{expectedVersion}.nupkg"
let packageDestination = Path.Combine(feedPath, packageName)

let manifestDestination =
    Path.Combine(feedPath, $"FsCgp.{expectedVersion}.manifest.json")

let sha256File (path: string) : string =
    use stream = File.OpenRead path
    SHA256.HashData stream |> Convert.ToHexString

let sha256Text (value: string) : string =
    SHA256.HashData(Encoding.UTF8.GetBytes value) |> Convert.ToHexString

let run (executable: string) (values: string list) : string =
    let start = ProcessStartInfo(executable)
    start.WorkingDirectory <- repository
    start.UseShellExecute <- false
    start.CreateNoWindow <- true
    start.RedirectStandardOutput <- true
    start.RedirectStandardError <- true
    values |> List.iter start.ArgumentList.Add
    use child = new Process(StartInfo = start)

    if not (child.Start()) then
        failwith $"Could not start {executable}."

    let output = child.StandardOutput.ReadToEndAsync()
    let errors = child.StandardError.ReadToEndAsync()
    child.WaitForExit()
    let captured = output.GetAwaiter().GetResult()
    let capturedErrors = errors.GetAwaiter().GetResult()

    if child.ExitCode <> 0 then
        failwith $"{executable} failed with exit code {child.ExitCode}.\n{captured}\n{capturedErrors}"

    if not (String.IsNullOrWhiteSpace capturedErrors) then
        eprintfn "%s" capturedErrors

    captured.Trim()

let git (values: string list) : string =
    run "git" ([ "-c"; $"safe.directory={repository}" ] @ values)

let sourceSnapshot () : SourceFile array * string =
    let project = XDocument.Load coreProject

    let testSources =
        (XDocument.Load testProject).Descendants(XName.Get "Compile")
        |> Seq.map (fun item -> Path.Combine(repository, "FsCgp.Tests", item.Attribute(XName.Get "Include").Value))

    let sourceNames =
        project.Descendants(XName.Get "Compile")
        |> Seq.map (fun item -> item.Attribute(XName.Get "Include").Value)
        |> Seq.append [ "FsCgp.fsproj"; "README.md" ]
        |> Seq.map (fun name -> Path.Combine(repository, "FsCgp", name))
        |> Seq.append testSources
        |> Seq.append
            [ Path.Combine(__SOURCE_DIRECTORY__, __SOURCE_FILE__)
              testProject
              Path.Combine(repository, "temp", "ActiveCacheBenchmark.fsx") ]
        |> Seq.distinct
        |> Seq.sortWith (fun left right -> StringComparer.Ordinal.Compare(left, right))
        |> Seq.toArray

    let files =
        sourceNames
        |> Array.map (fun path ->
            { Path = Path.GetRelativePath(repository, path).Replace('\\', '/')
              Sha256 = sha256File path })

    let fingerprint =
        files
        |> Array.map (fun file -> $"{file.Path}|{file.Sha256}")
        |> String.concat "\n"
        |> sha256Text

    files, fingerprint

let validatePreflight () : SourceFile array * string =
    let project = XDocument.Load coreProject
    let version = project.Descendants(XName.Get "Version") |> Seq.exactlyOne |> _.Value

    if version <> expectedVersion then
        failwith $"Release version mismatch: expected {expectedVersion}; source has {version}."

    if not (Directory.Exists feedPath) then
        failwith $"The existing local feed is missing: {feedPath}"

    if (File.GetAttributes feedPath).HasFlag FileAttributes.ReparsePoint then
        failwith $"Refusing to publish through a reparse-point feed: {feedPath}"

    if File.Exists packageDestination || File.Exists manifestDestination then
        failwith
            $"Version {expectedVersion} is already present locally. Increment the prerelease version; never overwrite."

    sourceSnapshot ()

let inspectPackage (path: string) : string =
    use archive = ZipFile.OpenRead path

    let requireEntry name =
        archive.GetEntry name
        |> Option.ofObj
        |> Option.defaultWith (fun () -> failwith $"Package is missing {name}.")

    use specification = (requireEntry "FsCgp.nuspec").Open()
    let document = XDocument.Load specification
    let ns = document.Root.Name.Namespace
    let metadata = document.Root.Element(ns + "metadata")
    let actualId = metadata.Element(ns + "id").Value
    let actualVersion = metadata.Element(ns + "version").Value

    if actualId <> "FsCgp" || actualVersion <> expectedVersion then
        failwith $"Unexpected package identity {actualId}/{actualVersion}."

    if
        archive.Entries
        |> Seq.exists (fun item -> item.FullName.Contains "FsCgp.Guided")
    then
        failwith "The core package must not contain guided companion assemblies."

    use assembly = (requireEntry "lib/net10.0/FsCgp.dll").Open()
    SHA256.HashData assembly |> Convert.ToHexString

let verifyTests (path: string) : unit =
    let document = XDocument.Load path
    let ns = document.Root.Name.Namespace
    let counters = document.Descendants(ns + "Counters") |> Seq.exactlyOne

    let count name =
        counters.Attribute(XName.Get name).Value |> Int32.Parse

    if count "passed" < 1 || count "failed" <> 0 || count "error" <> 0 then
        failwith "The release requires at least one passing test and no failures/errors."

let publish () : unit =
    let sourceFiles, sourceFingerprint = validatePreflight ()
    let commit = git [ "rev-parse"; "HEAD" ]
    let branch = git [ "branch"; "--show-current" ]

    let workingTreeDirty =
        not (String.IsNullOrWhiteSpace(git [ "status"; "--porcelain" ]))

    let releaseId =
        $"{expectedVersion}-{DateTime.UtcNow:yyyyMMddTHHmmss}-{Guid.NewGuid():N}"

    let staging = Path.Combine(repository, "artifacts", "local-release", releaseId)
    let testResults = Path.Combine(staging, "tests")
    let testResult = Path.Combine(testResults, "tests.trx")
    Directory.CreateDirectory testResults |> ignore
    printfn "Testing FsCgp %s at %s" expectedVersion sourceFingerprint

    run
        "dotnet"
        [ "test"
          testProject
          "--configuration"
          "Release"
          "--logger"
          "trx;LogFileName=tests.trx"
          "--results-directory"
          testResults ]
    |> printfn "%s"

    verifyTests testResult
    printfn "Packing core FsCgp only."

    run
        "dotnet"
        [ "pack"
          coreProject
          "--configuration"
          "Release"
          "--no-restore"
          "--output"
          staging
          "-p:ContinuousIntegrationBuild=true"
          $"-p:RepositoryCommit={commit}" ]
    |> printfn "%s"

    let _, afterFingerprint = sourceSnapshot ()

    if afterFingerprint <> sourceFingerprint then
        failwith "Core/release sources changed during validation; nothing will be published."

    let packagePath = Path.Combine(staging, packageName)
    let assemblyHash = inspectPackage packagePath
    let packageHash = sha256File packagePath

    let manifest =
        { SchemaVersion = 1
          PackageId = "FsCgp"
          PackageVersion = expectedVersion
          CreatedUtc = DateTime.UtcNow.ToString "O"
          RepositoryCommit = commit
          RepositoryBranch = branch
          RepositoryWorkingTreeDirty = workingTreeDirty
          SourceFingerprint = sourceFingerprint
          SourceFiles = sourceFiles
          PackageSha256 = packageHash
          AssemblySha256 = assemblyHash
          TargetFramework = "net10.0"
          TestsPassed = true
          TestResultPath = testResult
          TestResultSha256 = sha256File testResult
          FeedPath = feedPath }

    let manifestPath = Path.Combine(staging, "release-manifest.json")

    let json =
        JsonSerializer.Serialize(manifest, JsonSerializerOptions(WriteIndented = true))

    File.WriteAllText(manifestPath, json, UTF8Encoding(false))
    // Keep the package undiscoverable until its complete bytes have been checked.
    // The final same-directory rename is atomic and refuses an existing version.
    let pendingPackage =
        Path.Combine(feedPath, $"{packageName}.{Guid.NewGuid():N}.pending")

    File.Copy(packagePath, pendingPackage, false)

    if sha256File pendingPackage <> packageHash then
        failwith "Local feed staging package hash mismatch."

    File.Copy(manifestPath, manifestDestination, false)
    File.Move(pendingPackage, packageDestination, false)

    if sha256File packageDestination <> packageHash then
        failwith "Published package hash mismatch."

    printfn "published_package=%s" packageDestination
    printfn "package_sha256=%s" packageHash
    printfn "assembly_sha256=%s" assemblyHash
    printfn "source_fingerprint=%s" sourceFingerprint
    printfn "manifest=%s" manifestDestination

match arguments with
| [| "--preflight" |] ->
    let _, fingerprint = validatePreflight ()
    printfn "package=FsCgp/%s" expectedVersion
    printfn "source_fingerprint=%s" fingerprint
    printfn "feed=%s" feedPath
| [| "--publish" |] -> publish ()
| _ -> invalidArg "arguments" "Use --preflight or --publish. Publishing targets only E:\\s\\nuget_local."
