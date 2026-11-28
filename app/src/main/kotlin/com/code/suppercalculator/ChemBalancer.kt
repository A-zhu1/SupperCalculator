package com.code.suppercalculator

// 支持的常见元素（用于防呆校验）
val validElements = setOf(
    "H", "He", "Li", "Be", "B", "C", "N", "O", "F", "Ne", "Na", "Mg", "Al", "Si", "P", "S", "Cl", "Ar", "K", "Ca",
    "Sc", "Ti", "V", "Cr", "Mn", "Fe", "Co", "Ni", "Cu", "Zn", "Ga", "Ge", "As", "Se", "Br", "Kr", "Rb", "Sr", "Y", "Zr",
    "Nb", "Mo", "Tc", "Ru", "Rh", "Pd", "Ag", "Cd", "In", "Sn", "Sb", "Te", "I", "Xe", "Cs", "Ba", "La", "Ce", "W", "Pt", "Au", "Hg", "Pb"
)

// 常见气体集合（生成物包含这些则加 ↑）
val commonGases = setOf("H2", "O2", "N2", "Cl2", "CO2", "SO2", "NH3", "CH4", "NO", "NO2", "H2S")

// 常见沉淀集合（生成物包含这些则加 ↓）
val commonPrecipitates = setOf("AgCl", "BaSO4", "CaCO3", "BaCO3", "Cu(OH)2", "Fe(OH)3", "Mg(OH)2", "Al(OH)3", "Ag2CO3", "BaSO3")

object ChemBalancer {
    
    // 主入口：传入如 "C2H6 + O2 = CO2 + H2O"
    fun balance(input: String): String {
        try {
            // 统一符号
            val cleanStr = input.replace(" ", "")
                .replace("->", "=")
                .replace("→", "=")
                .replace("====", "=")
                .replace("==", "=")
            
            if (!cleanStr.contains("=")) return "错误：缺少等号（=）"
            val parts = cleanStr.split("=")
            if (parts.size != 2) return "错误：只能包含一个等号"
            
            val reactants = parts[0].split("+").filter { it.isNotEmpty() }
            val products = parts[1].split("+").filter { it.isNotEmpty() }
            
            val totalMolecules = reactants.size + products.size
            if (totalMolecules > 6) return "错误：物质过多，超出本地计算极限（最多6种）"

            // 提取所有分子中的元素成分（如果包含未知元素，这里会抛出异常被外层 catch）
            val rComps = reactants.map { parseFormula(it) }
            val pComps = products.map { parseFormula(it) }

            // 穷举搜索系数
            val maxCoef = 20
            val coefs = IntArray(totalMolecules) { 1 }
            
            if (solve(0, totalMolecules, maxCoef, coefs, rComps, pComps)) {
                // 构建反应物字符串
                val resR = reactants.mapIndexed { i, s -> 
                    "${if (coefs[i] == 1) "" else coefs[i]}$s" 
                }
                
                // 构建生成物字符串（加入气体和沉淀判断）
                val resP = products.mapIndexed { i, s -> 
                    val coef = if (coefs[reactants.size + i] == 1) "" else coefs[reactants.size + i].toString()
                    
                    // 判断是否需要加气体或沉淀符号
                    val suffix = if (commonGases.contains(s)) {
                        "↑"
                    } else if (commonPrecipitates.contains(s)) {
                        "↓"
                    } else {
                        ""
                    }
                    "$coef$s$suffix"
                }
                
                return "${resR.joinToString(" + ")} ==> ${resP.joinToString(" + ")}"
            } else {
                return "配平失败：无解或所需系数过大（最大支持20）"
            }
        } catch (e: Exception) {
            return e.message ?: "解析异常：格式不符合化学规则"
        }
    }

    // 穷举递归试凑系数
    private fun solve(index: Int, total: Int, max: Int, coefs: IntArray, rComps: List<Map<String, Int>>, pComps: List<Map<String, Int>>): Boolean {
        if (index == total - 1) {
            for (i in 1..max) {
                coefs[index] = i
                if (checkBalance(coefs, rComps, pComps)) return true
            }
            return false
        }
        for (i in 1..max) {
            coefs[index] = i
            if (solve(index + 1, total, max, coefs, rComps, pComps)) return true
        }
        return false
    }

    // 检查原子是否守恒
    private fun checkBalance(coefs: IntArray, rComps: List<Map<String, Int>>, pComps: List<Map<String, Int>>): Boolean {
        val allElements = (rComps.flatMap { it.keys } + pComps.flatMap { it.keys }).toSet()
        for (elem in allElements) {
            var leftCount = 0
            var rightCount = 0
            rComps.forEachIndexed { i, map -> leftCount += (map[elem] ?: 0) * coefs[i] }
            pComps.forEachIndexed { i, map -> rightCount += (map[elem] ?: 0) * coefs[rComps.size + i] }
            if (leftCount != rightCount) return false
        }
        return true
    }

    // 解析单个化学式（支持括号嵌套，含大小写防呆校验）
    private fun parseFormula(formula: String): Map<String, Int> {
        val counts = mutableMapOf<String, Int>()
        var i = 0
        val stack = mutableListOf<MutableMap<String, Int>>()
        stack.add(counts)

        while (i < formula.length) {
            val c = formula[i]
            if (c.isUpperCase()) {
                var elem = c.toString()
                i++
                // 检查后面是否跟小写字母（如 Ca、Fe）
                if (i < formula.length && formula[i].isLowerCase()) {
                    elem += formula[i]
                    i++
                }
                // 防呆校验：元素是否存在
                if (!validElements.contains(elem)) {
                    throw IllegalArgumentException("错误：未知元素 $elem（请检查大小写）")
                }

                var numStr = ""
                while (i < formula.length && formula[i].isDigit()) {
                    numStr += formula[i]; i++
                }
                val count = if (numStr.isEmpty()) 1 else numStr.toInt()
                stack.last()[elem] = (stack.last()[elem] ?: 0) + count
            } else if (c == '(') {
                i++
                stack.add(mutableMapOf())
            } else if (c == ')') {
                i++
                var numStr = ""
                while (i < formula.length && formula[i].isDigit()) {
                    numStr += formula[i]; i++
                }
                val multiplier = if (numStr.isEmpty()) 1 else numStr.toInt()
                val group = stack.removeAt(stack.size - 1)
                group.forEach { (k, v) -> stack.last()[k] = (stack.last()[k] ?: 0) + v * multiplier }
            } else {
                i++
            }
        }
        return counts
    }
}