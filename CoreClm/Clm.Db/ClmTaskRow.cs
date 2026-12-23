using System.ComponentModel.DataAnnotations;
using System.ComponentModel.DataAnnotations.Schema;

namespace Clm.Db;

/// <summary>One row of `clm.Task`. The order column is a non-key identity beside the Guid key.</summary>
[Table("Task", Schema = "clm")]
public class ClmTaskRow
{
    [Key]
    [DatabaseGenerated(DatabaseGeneratedOption.None)]
    [Column("taskId")]
    public Guid TaskId { get; set; }

    [DatabaseGenerated(DatabaseGeneratedOption.Identity)]
    [Column("taskOrder")]
    public long TaskOrder { get; set; }

    [Column("defaultValueId")]
    public long DefaultValueId { get; set; }

    [Column("taskStatusId")]
    public int TaskStatusId { get; set; }

    [Column("taskPriority")]
    public int TaskPriority { get; set; }

    [Column("numberOfAminoAcids")]
    public int NumberOfAminoAcids { get; set; }

    [Column("maxPeptideLength")]
    public int MaxPeptideLength { get; set; }

    [Column("numberOfRepetitions")]
    public int NumberOfRepetitions { get; set; }

    [Column("remainingRepetitions")]
    public int RemainingRepetitions { get; set; }

    /// <summary>Local time, as every time of the clm tables.</summary>
    [Column("createdOn", TypeName = "datetime")]
    public DateTime CreatedOn { get; set; }

    [Column("modifiedOn", TypeName = "datetime")]
    public DateTime ModifiedOn { get; set; }
}
