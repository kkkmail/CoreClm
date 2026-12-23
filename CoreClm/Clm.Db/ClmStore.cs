using Microsoft.EntityFrameworkCore;
using Microsoft.FSharp.Collections;
using Microsoft.FSharp.Core;

namespace Clm.Db;

/// <summary>
/// The queries and writes DbData needs, one method each, as F# reaches them: no context type is in any signature. Each
/// opens its own short-lived context. A failure throws; F# turns it into the operation's typed error.
/// </summary>
/// <remarks>
/// The connection string's own settings are kept; EF Core only adds an Application Name when the string has none.
/// Microsoft.Data.SqlClient encrypts and checks the server's certificate unless the string says otherwise.
/// </remarks>
public sealed class ClmStore(string connectionString)
{
    private readonly DbContextOptions<ClmDbContext> options =
        new DbContextOptionsBuilder<ClmDbContext>().UseSqlServer(connectionString).Options;

    /// <summary>A default value's row (loadClmDefaultValue).</summary>
    public FSharpOption<ClmDefaultValueRow> TryLoadDefaultValue(long defaultValueId)
    {
        using var db = new ClmDbContext(options);
        return SomeOf(db.DefaultValues.AsNoTracking().SingleOrDefault(d => d.DefaultValueId == defaultValueId));
    }

    /// <summary>Inserts or updates a default value by its procedure; answers the rows it changed (upsertClmDefaultValue).</summary>
    public FSharpOption<int> UpsertDefaultValue(long defaultValueId, string defaultRateParams, string? description)
    {
        using var db = new ClmDbContext(options);
        return RowCountOf(db, $"exec dbo.clm_upsertDefaultValue {defaultValueId}, {defaultRateParams}, {description}");
    }

    /// <summary>A task's command line parameters, by the time they were created (loadCommandLineParams).</summary>
    public FSharpList<ClmCommandLineParamRow> LoadCommandLineParams(Guid taskId)
    {
        using var db = new ClmDbContext(options);
        return ListModule.OfSeq(db.CommandLineParams.AsNoTracking().Where(p => p.TaskId == taskId).OrderBy(p => p.CreatedOn).ToList());
    }

    /// <summary>Inserts one command line parameter under a new id; the server sets its `createdOn` (addCommandLineParams).</summary>
    public void AddCommandLineParam(Guid taskId, decimal y0, decimal tEnd, bool useAbundant)
    {
        using var db = new ClmDbContext(options);

        db.CommandLineParams.Add(new ClmCommandLineParamRow
        {
            CommandLineParamId = Guid.NewGuid(),
            TaskId = taskId,
            Y0 = y0,
            TEnd = tEnd,
            UseAbundant = useAbundant,
        });

        db.SaveChanges();
    }

    /// <summary>A task's row (loadClmTask).</summary>
    public FSharpOption<ClmTaskRow> TryLoadTask(Guid taskId)
    {
        using var db = new ClmDbContext(options);
        return SomeOf(db.Tasks.AsNoTracking().SingleOrDefault(t => t.TaskId == taskId));
    }

    /// <summary>The tasks at the status with repetitions left, in no order (loadIncompleteClmTasks).</summary>
    public FSharpList<ClmTaskRow> LoadIncompleteTasks(int taskStatusId)
    {
        using var db = new ClmDbContext(options);
        return ListModule.OfSeq(db.Tasks.AsNoTracking().Where(t => t.RemainingRepetitions > 0 && t.TaskStatusId == taskStatusId).ToList());
    }

    /// <summary>Inserts a task; the server sets its order, its status and its `modifiedOn` (addClmTask).</summary>
    public void AddTask(
        Guid taskId,
        long defaultValueId,
        int taskPriority,
        int numberOfAminoAcids,
        int maxPeptideLength,
        int numberOfRepetitions,
        int remainingRepetitions,
        DateTime createdOn)
    {
        using var db = new ClmDbContext(options);

        db.Tasks.Add(new ClmTaskRow
        {
            TaskId = taskId,
            DefaultValueId = defaultValueId,
            TaskPriority = taskPriority,
            NumberOfAminoAcids = numberOfAminoAcids,
            MaxPeptideLength = maxPeptideLength,
            NumberOfRepetitions = numberOfRepetitions,
            RemainingRepetitions = remainingRepetitions,
            CreatedOn = createdOn,
        });

        db.SaveChanges();
    }

    /// <summary>Writes a task's repetitions left by its procedure; answers the rows it changed (updateClmTask).</summary>
    public FSharpOption<int> UpdateTask(Guid taskId, int remainingRepetitions)
    {
        using var db = new ClmDbContext(options);
        return RowCountOf(db, $"exec dbo.clm_updateTask {taskId}, {remainingRepetitions}");
    }

    /// <summary>A model's row (loadModelData).</summary>
    public FSharpOption<ClmModelDataRow> TryLoadModelData(Guid modelDataId)
    {
        using var db = new ClmDbContext(options);
        return SomeOf(db.ModelData.AsNoTracking().SingleOrDefault(m => m.ModelDataId == modelDataId));
    }

    /// <summary>The one number a procedure selects, how many rows it changed; None when it selects no row.</summary>
    private static FSharpOption<int> RowCountOf(ClmDbContext db, FormattableString procedure)
    {
        var counts = db.Database.SqlQuery<int>(procedure).ToList();
        return counts.Count == 0 ? FSharpOption<int>.None : FSharpOption<int>.Some(counts[0]);
    }

    private static FSharpOption<T> SomeOf<T>(T? row) where T : class =>
        row == null ? FSharpOption<T>.None : FSharpOption<T>.Some(row);
}
