type BinaryOp  = Literal['⋅', '+']
type UnaryOp   = Literal['*']

Char = str
type RegExp = int | Char | tuple[RegExp, UnaryOp] | tuple[RegExp, BinaryOp, RegExp]
