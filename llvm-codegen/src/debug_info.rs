use std::collections::HashMap;

use inkwell::debug_info::{DICompileUnit, DIFile, DILocalVariable, DIType, DebugInfoBuilder};

pub(crate) struct DebugInfo<'ctx> {
    dibuilder : DebugInfoBuilder<'ctx>,
    compile_unit: DICompileUnit<'ctx>,
    difile : DIFile<'ctx>,
    dilocals : HashMap<String, DILocalVariable<'ctx>>,
    ditypes : HashMap<String, DIType<'ctx>>
}

impl DebugInfo<'_> {

}