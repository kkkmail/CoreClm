using System.ComponentModel.DataAnnotations;
using System.ComponentModel.DataAnnotations.Schema;

namespace Clm.Db;

/// <summary>One row of `clm.CommandLineParam`: the values one run of a task's model takes.</summary>
[Table("CommandLineParam", Schema = "clm")]
public class ClmCommandLineParamRow
{
    [Key]
    [DatabaseGenerated(DatabaseGeneratedOption.None)]
    [Column("commandLineParamId")]
    public Guid CommandLineParamId { get; set; }

    [DatabaseGenerated(DatabaseGeneratedOption.Identity)]
    [Column("commandLineParamOrder")]
    public long CommandLineParamOrder { get; set; }

    [Column("taskId")]
    public Guid TaskId { get; set; }

    [Column("y0", TypeName = "money")]
    public decimal Y0 { get; set; }

    [Column("tEnd", TypeName = "money")]
    public decimal TEnd { get; set; }

    [Column("useAbundant")]
    public bool UseAbundant { get; set; }

    [Column("createdOn", TypeName = "datetime")]
    public DateTime CreatedOn { get; set; }
}
