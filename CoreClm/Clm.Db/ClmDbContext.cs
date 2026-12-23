using Microsoft.EntityFrameworkCore;

namespace Clm.Db;

/// <summary>
/// The clm tables the code uses, on SQL Server alone (STL 0256 .manual/002 section 1, task 2). The scripts in Sql/ContGen are the
/// only source of the schema: this context has no migrations and never creates it.
/// </summary>
public sealed class ClmDbContext(DbContextOptions<ClmDbContext> options) : DbContext(options)
{
    public DbSet<ClmDefaultValueRow> DefaultValues { get; set; } = null!;
    public DbSet<ClmTaskRow> Tasks { get; set; } = null!;
    public DbSet<ClmCommandLineParamRow> CommandLineParams { get; set; } = null!;
    public DbSet<ClmModelDataRow> ModelData { get; set; } = null!;

    /// <summary>
    /// The columns the server fills because no insert names them. The other columns with a default in the scripts are
    /// always written, zero included, so they must not be listed here.
    /// </summary>
    protected override void OnModelCreating(ModelBuilder modelBuilder)
    {
        modelBuilder.Entity<ClmTaskRow>().Property(t => t.TaskStatusId).HasDefaultValue(0);
        modelBuilder.Entity<ClmTaskRow>().Property(t => t.ModifiedOn).HasDefaultValueSql("getdate()");
        modelBuilder.Entity<ClmCommandLineParamRow>().Property(p => p.CreatedOn).HasDefaultValueSql("getdate()");
    }
}
