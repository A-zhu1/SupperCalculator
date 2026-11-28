package com.code.suppercalculator

import kotlin.math.*

// 🔥 全局设置中心，用于控制 DEG/RAD
object GlobalSettings {
    var isDEG = true // 默认使用角度制
}

// ================= 表达式解析引擎 =================
class MathEvaluator(private val expression: String) {
    private var pos = -1
    private var ch = 0

    fun evaluate(xValue: Float): Float {
        pos = -1
        nextChar()
        val result = parseExpression(xValue)
        return if (pos < expression.length) Float.NaN else result
    }

    private fun nextChar() { ch = if (++pos < expression.length) expression[pos].code else -1 }
    
    private fun eat(charToEat: Int): Boolean {
        while (ch == ' '.code) nextChar()
        if (ch == charToEat) { nextChar(); return true }
        return false
    }

    private fun parseExpression(x: Float): Float {
        var result = parseTerm(x)
        while (true) {
            if (eat('+'.code)) result += parseTerm(x)
            else if (eat('-'.code)) result -= parseTerm(x)
            else return result
        }
    }

    private fun parseTerm(x: Float): Float {
        var result = parseFactor(x)
        while (true) {
            if (eat('*'.code)) result *= parseFactor(x)
            else if (eat('/'.code)) {
                val divisor = parseFactor(x)
                result = if (divisor == 0f) Float.NaN else result / divisor
            } else return result
        }
    }

    private fun parseFactor(x: Float): Float {
        if (eat('+'.code)) return parseFactor(x)
        if (eat('-'.code)) return -parseFactor(x)
        var result = parsePrimary(x)
        if (eat('^'.code)) result = result.pow(parseFactor(x))
        return result
    }

    private fun parsePrimary(x: Float): Float {
        if (eat('('.code)) {
            val result = parseExpression(x)
            eat(')'.code)
            return result
        }
        val startPos = pos
        while (Character.isLetterOrDigit(ch) || ch == '.'.code) nextChar()
        val token = expression.substring(startPos, pos)
        
        return when {
            token.equals("x", ignoreCase = true) -> x
            token.equals("pi", ignoreCase = true) -> PI.toFloat()
            token.equals("e", ignoreCase = true) -> E.toFloat()
            
            // 包含 DEG/RAD 判断的三角函数
            token.equals("sin", ignoreCase = true) -> {
                val v = parsePrimary(x)
                sin(if (GlobalSettings.isDEG) Math.toRadians(v.toDouble()).toFloat() else v)
            }
            token.equals("cos", ignoreCase = true) -> {
                val v = parsePrimary(x)
                cos(if (GlobalSettings.isDEG) Math.toRadians(v.toDouble()).toFloat() else v)
            }
            token.equals("tan", ignoreCase = true) -> {
                val v = parsePrimary(x)
                tan(if (GlobalSettings.isDEG) Math.toRadians(v.toDouble()).toFloat() else v)
            }
            
            token.equals("ln", ignoreCase = true) -> ln(parsePrimary(x))
            token.equals("log", ignoreCase = true) -> log10(parsePrimary(x))
            token.equals("sqrt", ignoreCase = true) -> sqrt(parsePrimary(x))
            token.equals("abs", ignoreCase = true) -> abs(parsePrimary(x))
            
            token.isNotEmpty() && token.all { it.isDigit() || it == '.' } -> token.toFloatOrNull() ?: Float.NaN
            else -> Float.NaN
        }
    }
}

// ================= 分数运算核心 =================
data class Fraction(val num: Int, val den: Int) {
    init { require(den != 0) }
    
    fun simplify(): Fraction { 
        val g = gcd(abs(num), abs(den)); 
        return if (den < 0) Fraction(-num / g, -den / g) else Fraction(num / g, den / g) 
    }
    
    fun pow(exp: Int): Fraction { 
        var n = 1; var d = 1; 
        repeat(exp) { n *= num; d *= den }; 
        return Fraction(n, d).simplify() 
    }
    
    override fun toString(): String = if (den == 1) "$num" else "$num/$den"
    
    operator fun plus(other: Fraction) = Fraction(num * other.den + other.num * den, den * other.den).simplify()
    operator fun minus(other: Fraction) = Fraction(num * other.den - other.num * den, den * other.den).simplify()
    operator fun times(other: Fraction) = Fraction(num * other.num, den * other.den).simplify()
    operator fun div(other: Fraction) = Fraction(num * other.den, den * other.num).simplify()
    
    companion object { 
        fun gcd(a: Int, b: Int): Int = if (b == 0) a else gcd(b, a % b) 
    }
}

// 连分数逼近算法（将小数转为最接近的分数）
fun approximateFraction(x: Double, maxDenominator: Int = 1000): Fraction {
    var h1 = 1; var h0 = 0; var k1 = 0; var k0 = 1; var b = x
    do {
        val a = b.toInt(); val h2 = a * h1 + h0; val k2 = a * k1 + k0
        if (k2 > maxDenominator) break
        h0 = h1; h1 = h2; k0 = k1; k1 = k2; if (b - a < 1e-6) break; b = 1.0 / (b - a)
    } while (true)
    return Fraction(h1, k1).simplify()
}

// 根式化简算法（如 8 -> 2√2）
fun simplifySqrt(n: Int): String {
    if (n <= 0) return "0"; if (n == 1) return "1"
    var target = n; var outside = 1; var i = 2
    while (i * i <= target) { 
        if (target % (i * i) == 0) { outside *= i; target /= (i * i) } else i++ 
    }
    return when { 
        target == 1 -> "$outside"
        outside == 1 -> "√$target"
        else -> "${outside}√$target" 
    }
}