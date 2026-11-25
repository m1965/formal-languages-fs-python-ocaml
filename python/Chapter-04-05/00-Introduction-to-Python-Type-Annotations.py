# ---
# jupyter:
#   jupytext:
#     text_representation:
#       extension: .py
#       format_name: percent
#       format_version: '1.3'
#       jupytext_version: 1.19.6
#   kernelspec:
#     display_name: Python 3 (ipykernel)
#     language: python
#     name: python3
# ---

# %% [markdown]
# # An introduction to Gradual Typing in Python
#
# Gradual typing is a programming language feature that allows developers to gradually add type annotations to their code. In Python, this means you can mix statically typed and dynamically typed code within the same program, taking advantage of both worlds. Type annotations can be added to variables, function parameters, and function return values, offering better documentation and enabling more robust static analysis through tools like [mypy](https://mypy-lang.org/) or [Pyright](https://github.com/microsoft/pyright). The type system is designed to be flexible and can accommodate a wide range of patterns, including 
# + *generic types*, 
# + *union types*, and 
# + *user defined types*. 
#
# By incrementally adding type annotations, developers can make their Python code more self-explanatory, easier to debug, and more maintainable, while also catching potential type errors before runtime. 

# %% [markdown]
# ## The Type Checker
#
# In this notebook, we use the type checker [*basedpyright*](https://docs.basedpyright.com), which is a variant
# of [*Pyright*](https://github.com/microsoft/pyright).  In *JupyterLab*, the extension *jupyterlab-lsp* runs
# *basedpyright* in the background: type errors are underlined while you type, and the error message is shown
# when the mouse pointer rests on the underlined code.  On the command line, the command
# ```
# basedpyright 00-Introduction-to-Python-Type-Annotations.ipynb
# ```
# checks the whole notebook.  Note that this notebook contains some errors on purpose, in order to show how the
# type checker finds them.
#
# Both packages, `basedpyright` and `jupyterlab-lsp`, are installed by the script `fl.sh`.  Start `jupyter lab` in
# the directory `Python`, so that the settings in `pyrightconfig.json` are used.

# %% [markdown]
# ## Finding Errors by Type Checking
#
# The following two lines contain an error that the type checker is able to find: the function `input` returns a string and a string cannot be added to a number.

# %%
number = input("What is your favourite number? ")
print("It is", number + 1)  

# %% [markdown]
# The correct version of the two lines above would have been as follows:

# %%
number = int(input("What is your favourite number? "))
print(f'It is {number + 1}.') 


# %% [markdown]
# ## Type Annotations
#
# The most basic form of type checking in Python is specifying the types of variables and function return values.
# To type check a function, you annotate the type of a parameter by putting a colon after the name of the variable. 
# The return type of the function is specified using the `->` syntax as shown below.

# %% [markdown]
# **Function `add(a, b)`**
# - *Input:* `a` and `b` are integers.
# - *Output:* The sum of `a` and `b`.

# %%
def add(a: int, b: int) -> int:
    return a + b


# %% [markdown]
# In the next cell the **type checker** tells us, that we have called the function `add` with strings instead of integers.  
# The **Python interpreter** executes this cell without encountering an error, since the interpreter does not care about the type annotations. 

# %%
name = 'Karl'
add('Hello ', name)    

# %% [markdown]
# If necessary, we can inspect the type annotations of a function at runtime via the attribute `__annotations__` as shown below.

# %%
add.__annotations__


# %% [markdown]
# If we do not use type annotations for a function `f`, the dictionary `f.__annotations__` is empty.

# %% [markdown]
# **Function `sub(a, b)`**
# - *Input:* `a` and `b` are numbers.  This function has no type annotations.
# - *Output:* The difference `a - b`.

# %%
def sub(a, b):
    return a - b


# %%
sub.__annotations__


# %% [markdown]
# ## Built-in Types
#
# The type checker supports all built-in Python types like `int`, `float`, `str`, and `bool`.
# Complex types like `list`, `tuple`, and `dict` are also supported.  

# %% [markdown]
# The function `average(L)` computes the arithmetic mean of the numbers in the list `L`. 

# %% [markdown]
# **Function `average(numbers)`**
# - *Input:* `numbers` is a non-empty list of numbers.
# - *Output:* The arithmetic mean of `numbers`.

# %%
def average(numbers: list[int|float]) -> float:
    return sum(numbers) / len(numbers)


# %%
average([1, 2, 3, 4])


# %% [markdown]
# ## Custom Types
# You can define your own types using the `class` keyword. Note that the parameter `self` should not have a type annotation.
# The reason is that `self` implicitly has the type `Person`.

# %%
class Person:
    def __init__(self, name: str):
        self.name = name

    def greet(self) -> str:
        return f"Hello, {self.name}!"


# %% [markdown]
# When a function does not return a value, the return type is `None`.

# %% [markdown]
# **Function `salve(p)`**
# - *Input:* `p` is an object of the class `Person`.
# - *Output:* `None`.  The function prints a greeting for `p`.

# %%
def salve(p: Person) -> None:
    print(p.greet())


# %%
jc = Person('Julius Caesar')
salve(jc)


# %% [markdown]
# The function `greet_name` either accepts a string representing a name as its argument, 
# or it accepts a dictionary as its argument.  The dictionary is supposed to store both 
# the first name under the key `given` and the last name under the key `family`.  
#
# The *union* operator `|` can be used to express the fact that `name`can either be a
# `str` or a `dict[str, str]`.

# %% [markdown]
# **Function `greet_name(name)`**
# - *Input:* `name` is either a string or a dictionary with the keys `given` and `family`.
# - *Output:* A greeting for the given name.

# %%
def greet_name(name: str | dict[str, str]) -> str:
    if isinstance(name, str):
        return 'Hi ' + name + '!'
    if isinstance(name, dict):
        return f"Bienvenido, Señor {name['given']} {name['family']}."


# %%
greet_name("Alice")

# %%
greet_name({'given': 'Esteban', 'family': 'Ramirez'})

# %% [markdown]
# ## Typing Generic Functions Using `TypeVar`

# %%
from typing import TypeVar

# %% [markdown]
# The next example shows how to type *generic*  functions.  This is done using the function `TypeVar`, 
# which creates a new type variable.

# %%
S = TypeVar('S')
T = TypeVar('T')


# %% [markdown]
# The function `swap` takes a pair (a 2-tuple) and swaps its components.  The first component has the type `S`,
# the second component has the type `T`.  The function `swap` is *generic*, meaning it is able to handle pairs
# of integers, strings, or any other types.

# %% [markdown]
# **Function `swap(pair)`**
# - *Input:* `pair` is a pair whose components have the types `S` and `T`.
# - *Output:* The pair with its two components swapped.

# %%
def swap(pair: tuple[S, T]) -> tuple[T, S]:
    x, y = pair
    return y, x


# %% [markdown]
# In the next cell, both type variables `S` and `T` are instantiated as `int`.

# %%
swap((1, 2))

# %% [markdown]
# In the following cell, both type variables `S` and `T` are instantiated as `str`.

# %%
swap(('a', 'b'))

# %% [markdown]
# Below, the type variable `S` is instantiated as `int`, while `T` is instantiated as `str`.

# %%
swap((1, 'a'))


# %% [markdown]
# ## Typing Generic Functions Using Square Brackets

# %% [markdown]
# **Function `rotate(triple)`**
# - *Input:* `triple` is a triple whose components have the types `U`, `V`, and `W`.
# - *Output:* The triple rotated to the left by one position.

# %%
def rotate[U,V,W](triple: tuple[U, V, W]) -> tuple[V, W, U]:
    x, y, z = triple
    return y, z, x


# %%
rotate( (1, 'a', True) )

# %% [markdown]
# ## Recursive Types

# %%
from typing import Literal

# %%
type Operator = Literal['+', '-', '*', '/']

# %%
type Expression = float | str | tuple[Expression, Operator, Expression] 


# %% [markdown]
# The function `differentiate(e, x)` takes an arithmetic expression `e` and a variable `x`
# and compute the derivative of `e` with respect to `x`.

# %% [markdown]
# **Function `differentiate(expr, var)`**
# - *Input:* `expr` is an arithmetic expression and `var` is the name of a variable.
# - *Output:* The derivative of `expr` with respect to `var`.

# %%
def differentiate(expr: Expression, var: str = 'x') -> Expression:
    match expr:
        case float():
            return 0.0
        case str():
            return 1.0 if expr == var else 0.0
        case (lhs, op, rhs):
            dLhs = differentiate(lhs, var)
            dRhs = differentiate(rhs, var)
            match op:
                case '+':
                    return (dLhs, '+', dRhs)
                case '-':
                    return (dLhs, '-', dRhs)
                case '*':
                    p1: Expression = (dLhs, '*',  rhs)
                    p2: Expression = ( lhs, '*', dRhs)    
                    return (p1, '+', p2)
                case '/':
                    q1: Expression = (dLhs, '*',  rhs)
                    q2: Expression = ( lhs, '*', dRhs)    
                    numerator   : Expression = (q1, '-', q2)
                    denominator : Expression = (rhs, '*', rhs)
                    return (numerator, '/', denominator)
    return 0.0


# %% [markdown]
# The following version of `differentiate` does not declare the types of its local variables.  Here, the type
# checker reports an error in the case of a division: it infers the type of the variable `numerator` from the
# tuple on its right-hand side, and in doing so it widens the operators `'*'` and `'-'` to the type `str`.
# However, the type `Expression` only allows the operators `'+'`, `'-'`, `'*'`, and `'/'`.  This is the reason why
# the previous version declares the types of its local variables as `Expression`.

# %% [markdown]
# **Function `differentiate(expr, var)`**
# - *Input:* `expr` is an arithmetic expression and `var` is the name of a variable.
# - *Output:* The derivative of `expr` with respect to `var`.

# %%
def differentiate(expr: Expression, var: str = 'x') -> Expression:
    match expr:
        case float():
            return 0.0
        case str():
            return 1.0 if expr == var else 0.0
        case (lhs, op, rhs):
            dLhs = differentiate(lhs, var)
            dRhs = differentiate(rhs, var)
            match op:
                case '+':
                    return (dLhs, '+', dRhs)
                case '-':
                    return (dLhs, '-', dRhs)
                case '*':
                    return ((dLhs, '*', rhs), '+', (lhs, '*', dRhs))
                case '/':
                    numerator   = ((dLhs, '*', rhs), '-', (lhs, '*', dRhs))
                    denominator = (rhs, '*', rhs)
                    return (numerator, '/', denominator)
    return 0.0


# %%
differentiate((1.0, '/', (1.0, '+', ('x', '*', 'x'))), 'x')

# %%
