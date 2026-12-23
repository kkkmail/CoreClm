using System.ComponentModel.DataAnnotations;
using System.ComponentModel.DataAnnotations.Schema;

namespace Clm.Db;

/// <summary>One row of `clm.DefaultValue`: a default value's rate parameters as JSON, under the id the code gives it.</summary>
[Table("DefaultValue", Schema = "clm")]
public class ClmDefaultValueRow
{
    [Key]
    [DatabaseGenerated(DatabaseGeneratedOption.None)]
    [Column("defaultValueId")]
    public long DefaultValueId { get; set; }

    [Column("defaultRateParams")]
    public string DefaultRateParams { get; set; } = null!;

    [Column("description")]
    public string? Description { get; set; }
}
