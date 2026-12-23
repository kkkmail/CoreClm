using System.ComponentModel.DataAnnotations;
using System.ComponentModel.DataAnnotations.Schema;

namespace Clm.Db;

/// <summary>One row of `clm.ModelData`: a generated model, its parameters as JSON and its calculation data as zipped JSON.</summary>
[Table("ModelData", Schema = "clm")]
public class ClmModelDataRow
{
    [Key]
    [DatabaseGenerated(DatabaseGeneratedOption.None)]
    [Column("modelDataId")]
    public Guid ModelDataId { get; set; }

    [DatabaseGenerated(DatabaseGeneratedOption.Identity)]
    [Column("modelDataOrder")]
    public long ModelDataOrder { get; set; }

    [Column("taskId")]
    public Guid TaskId { get; set; }

    [Column("seedValue")]
    public int? SeedValue { get; set; }

    [Column("modelDataParams")]
    public string ModelDataParams { get; set; } = null!;

    [Column("modelBinaryData")]
    public byte[] ModelBinaryData { get; set; } = null!;

    [Column("createdOn", TypeName = "datetime")]
    public DateTime CreatedOn { get; set; }
}
