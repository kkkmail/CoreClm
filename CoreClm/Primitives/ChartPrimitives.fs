namespace Primitives

open System.IO
open Plotly.NET
//open Plotly.NET.GenericChart
open Giraffe.ViewEngine
open Softellect.Sys.Primitives

module ChartPrimitives =

    type ChartHeading =
        | ChartHeading of string

        member this.value = let (ChartHeading v) = this in v


    type ChartText =
        | ChartText of string

        member this.value = let (ChartText v) = this in v


    type ChartDescription =
        {
            Heading : ChartHeading
            Text : ChartText
        }


    let toDescription (h : ChartHeading) (t : ChartText) : ChartDescription =
        {
            Heading = h
            Text = t
        }


    let toEmbeddedHtmlWithDescription (description : ChartDescription) (gChart : GenericChart) : FileTextContent =
        // let chartMarkup =
        //     toChartHTML gChart
        //
        // HTML.doc
        //     .Replace("[CHART]", chartMarkup)
        //     .Replace("[DESCRIPTION]", description.Text)
        //     .Replace("[ADDITIONAL_HEAD_TAGS]", description.Heading)

        let plotlyRef = PlotlyJSReference.Full

        let displayOpts =
            DisplayOptions.init(
                AdditionalHeadTags = [
                    script [_src description.Heading.value] []
                ],
                //Description = [
                //    h1 [] [str description.Heading]
                //    h2 [] [str description.Text]
                //    // h1 [] [str description.Text]
                //],
                PlotlyJSReference = plotlyRef
            )

        let result =
            gChart
            |> Chart.withDisplayOptions(displayOpts)
            |> GenericChart.toEmbeddedHTML

        FileTextContent result


    let getChart fileName d ch =
        {
            textContent = toEmbeddedHtmlWithDescription d ch
            fileName = fileName
        }
        //|> HtmlChart
