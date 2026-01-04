namespace PhysicsIllustrations.App.Converters

open System
open System.Globalization
open Avalonia.Data.Converters

/// Converter to show "Start Animation" or "Stop Animation" based on IsAnimating state
type AnimationButtonTextConverter() =
    interface IValueConverter with
        member _.Convert(value: obj, targetType: Type, parameter: obj, culture: CultureInfo) =
            match value with
            | :? bool as isAnimating ->
                if isAnimating then
                    box "Stop Animation"
                else
                    box "Start Animation"
            | _ -> box "Start Animation"

        member _.ConvertBack(value: obj, targetType: Type, parameter: obj, culture: CultureInfo) =
            raise (NotImplementedException())
