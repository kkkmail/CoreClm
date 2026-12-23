namespace Analytics

open System
open System.IO
open Microsoft.FSharp.Core
open ClmSys.ContGenPrimitives
open ClmSys.ModelPrimitives
open Clm.ModelParams
open Clm.ChartData
open ClmSys.GeneralErrors
open ClmSys.ClmErrors
open Primitives.ChartPrimitives
open Plotly.NET
open Giraffe.ViewEngine
open Softellect.Sys.Errors
open Softellect.Sys.Primitives
open Softellect.DistributedProcessing.Primitives.Common

module ChartExt =

    /// Whether a saved chart is also opened in the browser.
    type ChartDisplay =
        | ShowInBrowser
        | SaveWithoutShowing


    /// The folder a chart is saved in.
    type ChartFolder =
        | UseTempFolder
        | UseResultFolder


    let private emptyHeading = ChartHeading ""


    type Chart with

        /// Show chart in browser
        static member ShowWithDescription1 (show : ChartDisplay) (d : ChartText) (ch:GenericChart) =
            let guid = Guid.NewGuid().ToString()
            let description = toDescription emptyHeading d
            let html = toEmbeddedHtmlWithDescription description ch
            let tempPath = Path.GetTempPath()
            let file = $"%s{guid}.html"
            let path = Path.Combine(tempPath, file)
            File.WriteAllText(path, html.value)

            match show with
            | ShowInBrowser -> System.Diagnostics.Process.Start(path) |> ignore
            | SaveWithoutShowing -> ()


        /// Saves chart in a specified file name and shows it in the browser. The caller is responsible for full path / filename / extension.
        static member ShowFileWithDescription (show : ChartDisplay) (fullFileName : FileName) (d : ChartText) (ch:GenericChart) =
            let description = toDescription emptyHeading d
            let html = toEmbeddedHtmlWithDescription description ch
            File.WriteAllText(fullFileName.value, html.value)

            match show with
            | ShowInBrowser -> System.Diagnostics.Process.Start(fullFileName.value) |> ignore
            | SaveWithoutShowing -> ()


    type PlotDataInfo =
        {
            resultInfo : ClmResultInfo
            chartFolder : ChartFolder
        }

        static member defaultValue =
            {
                resultInfo = ClmResultInfo.defaultValue
                chartFolder = UseResultFolder
            }


    type ChartType
        with

        member ct.fileSuffix =
            match ct with
            | PlotAminoAcids -> "aa"
            | PlotEnantiomericExcess -> "ee"
            | PlotTotalSubst -> "ts"

        member private ct.getFileNameImpl (i : PlotDataInfo) (modelDataId : ModelDataId) (y0 : InitialConcentration) (tEnd : EvolutionTime) : FileName =
            let suffix = ct.fileSuffix
            let separator = i.resultInfo.separator.value
            let resultLocation = i.resultInfo.resultLocation.value

            let fileName =
                [
                    modelDataId.modelName
                    separator
                    (int y0.value).ToString().PadLeft(3, '0')
                    (int tEnd.value).ToString().PadLeft(5, '0')
                    suffix
                ]
                |> String.concat separator

            printfn $"ChartType.getFileNameImpl: Creating folder: %A{resultLocation}"
            Directory.CreateDirectory(resultLocation) |> ignore
            Path.Combine(resultLocation, fileName + ".html") |> FileName

        member ct.getFileName (i : PlotDataInfo, d : ChartData) : FileName =
            ct.getFileNameImpl i d.initData.modelDataId d.initData.y0 d.initData.tEnd


    let showChart (i : PlotDataInfo) (show : ChartDisplay) (fileName : FileName) : ChartText -> GenericChart -> unit =
        match i.chartFolder with
        | UseTempFolder -> Chart.ShowWithDescription1 show
        | UseResultFolder -> Chart.ShowFileWithDescription show fileName


    type TextResult
        with

        /// Saves the chart under its file name and opens it in the browser.
        member chart.showHtmlChart () : UnitResult =
            try
                File.WriteAllText(chart.fileName.value, chart.textContent.value)
                System.Diagnostics.Process.Start(chart.fileName.value) |> ignore
                Ok()
            with
            | e -> e |> GeneralFileExn |> ClmFileErr |> Result.Error


    type FileName
        with

        /// This name with the extension .html, added when it is missing.
        member this.toHtmlFileName : FileName =
            let fileName = this.value

            if fileName.EndsWith(".html", StringComparison.OrdinalIgnoreCase) then fileName
            else fileName + ".html"
            |> FileName


    let getHtmlChart (fileName : FileName) (d : ChartDescription) (ch : GenericChart) : CalculationResult =
        {
            textContent = toEmbeddedHtmlWithDescription d ch
            fileName = fileName.toHtmlFileName
        }
        |> TextResult
