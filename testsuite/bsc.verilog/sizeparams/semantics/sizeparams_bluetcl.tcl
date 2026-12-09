namespace import ::Bluetcl::*

flags set {-verilog}
module load mkRevPair
puts "=== mkRevPair ports ==="
foreach p [module ports mkRevPair] {
    puts $p
}
puts "=== mkRevPair porttypes ==="
foreach pt [module porttypes mkRevPair] {
    puts $pt
}

module load mkParamLibState
puts "=== mkParamLibState ports ==="
foreach p [module ports mkParamLibState] {
    puts $p
}
puts "=== mkParamLibState porttypes ==="
foreach pt [module porttypes mkParamLibState] {
    puts $pt
}
