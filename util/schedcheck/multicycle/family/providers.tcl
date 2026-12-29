# Read the actual exported relations of every implementation in the family.
namespace import ::Bluetcl::*
flags set {-verilog}
foreach age {0 1 2 3} {
    set name mkProvider$age
    module load $name
    foreach entry [schedule methodinfo $name] {
        lassign $entry method relations
        foreach pair $relations {puts [join [list $age $method {*}$pair] "\t"]}
    }
}
