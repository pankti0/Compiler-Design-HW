package sutd.compiler.regexmatch

object RegExp {
    enum RE {
        case Choice(r1:RE, r2:RE)
        case Seq(r1:RE, r2:RE)
        case Star(r:RE)
        case Epsilon
        case Letter(l:Char)
        case Phi
    }

    import RE.* 

    def eps(r:RE):Boolean = r match {
        case Choice(r1, r2) => eps(r1) || eps(r2)
        case Seq(r1, r2) => eps(r1) && eps(r2)
        case Star(_) => true
        case Epsilon => true
        case Letter(_) => false
        case Phi => false
    }

    def deriv(r:RE, l:Char):RE = r match {
        case Phi => Phi
        case Epsilon => Phi
        case Letter(l1) => if (l1 == l) Epsilon else Phi
        case Choice(r1, r2) => Choice(deriv(r1, l), deriv(r2, l))
        case Seq(r1, r2) => 
            if (eps(r1)) {
                Choice(Seq(deriv(r1, l), r2), deriv(r2, l))
            } else {
                Seq(deriv(r1, l), r2)
            }
        case Star(r1) => Seq(deriv(r1, l), Star(r1))
    }

    def wordMatch(w:List[Char], r:RE):Boolean = w match {
        case Nil => eps(r)
        case l :: w1 => wordMatch(w1, deriv(r, l))
    }
}