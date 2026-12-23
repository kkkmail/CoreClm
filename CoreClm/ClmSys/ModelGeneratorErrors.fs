namespace ClmSys

open ClmSys.ContGenPrimitives

module ModelGeneratorErrors =

    type GenerateModelCodeError =
        | UnableLoadModelCodeParamsErr of ClmTaskId
        | UnableSaveModelCodeErr of ClmTaskId


    type GenerateModelError =
        | UnableLoadModelParamsErr of ClmTaskId
        | UnableUpsertModelDataErr of ClmTaskId
        | TaskCompletedErr of ClmTaskId


    type ModelGeneratorError =
        | GenerateModelCodeErr of GenerateModelCodeError
        | GenerateModelErr of GenerateModelError
