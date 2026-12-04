using Base: Callable

const _breakpoints = AbstractBreakpoint[]

"""
    breakpoints()::Vector{AbstractBreakpoint}

Return an array with all breakpoints.

The returned array is a copy of the internal breakpoint registry; mutating it does
not affect the set of breakpoints. Use [`remove`](@ref), [`enable`](@ref), and
[`disable`](@ref) to update the breakpoints themselves.
"""
breakpoints() = copy(_breakpoints)


const breakpoint_update_hooks = []
"""
    on_breakpoints_updated(f)

Register a two-argument function to be called after any update to the set of all
breakpoints. This includes their creation, deletion, enabling and disabling.

The function `f` should take two inputs:
 - First argument is the function performing the update, provided to allow dispatch
   on its type. It will be one of:
   -  `::typeof(breakpoint)` for the creation,
   -  `::typeof(remove)` for the deletion.
   -  `::typeof(update_states)` for disable/enable/toggleing
 - Second argument is the breakpoint object that was changed.

If only desiring to handle some kinds of update, `f` should have fallback methods
to do nothing in the general case.

!!! warning
    This feature is experimental, and may be modified or removed in a minor release.
"""
on_breakpoints_updated(f) = push!(breakpoint_update_hooks, f)


"""
    firehooks(hooked_fun, bp::AbstractBreakpoint)

Trigger all hooks that were registered with [`on_breakpoints_updated`](@ref),
passing them the `hooked_fun` and the `bp`.
This should be called whenever the set of breakpoints is updated.
`hooked_fun` is the function doing the update, and `bp` is the relevent breakpoint being
updated _after_ the update is applied.

!!! warning
    This feature is experimental, and may be modified or removed in a minor release.
"""
function firehooks(hooked_fun, bp::AbstractBreakpoint)
    for hook in breakpoint_update_hooks
        try
            hook(hooked_fun, bp)
        catch err
            @warn "Hook function errored" hook hooked_fun bp exception=err
        end
    end
end

function add_to_existing_framecodes(bp::AbstractBreakpoint)
    # Cover both caches: `genframedict` holds the framecodes for expanded @generated
    # bodies, which would otherwise never receive breakpoints added after they were cached.
    seen = Base.IdSet{FrameCode}()
    for framecode in Iterators.flatten((values(framedict), values(genframedict)))
        framecode in seen && continue
        push!(seen, framecode)
        add_breakpoint_if_match!(framecode, bp)
    end
end

function add_breakpoint_if_match!(framecode::FrameCode, bp::BreakpointSignature)
    if framecode_matches_breakpoint(framecode, bp)
        matching_file = (framecode.scope::Method).file
        stmtidxs = bp.line === 0 ? Int[1] : statementnumbers(framecode, bp.line, matching_file)
        breakpoint!(framecode, stmtidxs, bp.condition, bp.enabled[])
        bp.sig === nothing || restrict_breakpoint!(framecode, stmtidxs, bp.sig)
        foreach(stmtidx -> push!(bp.instances, BreakpointRef(framecode, stmtidx)), stmtidxs)
        return
    end
end

function framecode_matches_breakpoint(framecode::FrameCode, bp::BreakpointSignature)
    function extract_function_from_method(m::Method)
        sig = Base.unwrap_unionall(m.sig)::DataType
        ft0 = sig.parameters[1]
        ft = Base.unwrap_unionall(ft0)
        # Check `isa` first: `ft` can be a non-Type (e.g. `Vararg`), on which `<:` throws.
        if isa(ft, DataType) && ft <: Function && isdefined(ft, :instance)
            return ft.instance
        elseif _isType(ft)
            return _Type_parameter(ft)
        else
            return ft
        end
    end

    meth = framecode.scope
    # A breakpoint set on a type should also cover constructor methods that dispatch on a
    # parameterization of it, e.g. `breakpoint(Constructor)` must fire for
    # `Constructor{Int}(x)`, whose extracted `f` is `Constructor{T}` (issue #525).
    function same_typename(@nospecialize(a), @nospecialize(b))
        a isa Type && b isa Type || return false
        au, bu = Base.unwrap_unionall(a), Base.unwrap_unionall(b)
        return au isa DataType && bu isa DataType && au.name === bu.name
    end
    meth isa Method || return false
    bp.f isa Method && return meth === bp.f
    f = extract_function_from_method(meth)
    if !(bp.f === f || same_typename(bp.f, f) ||
            (f === Core.kwcall && let ftype = (Base.unwrap_unionall(meth.sig)::DataType).parameters[3]
                isa(ftype, Type) && !Base.has_free_typevars(ftype) && bp.f isa ftype
            end))
        return false
    end
    bp.sig === nothing && return true
    # A keyword method is `kwcall(::NamedTuple, f, args...)`. Compare `sig` with
    # the positional part `(f, args...)`, which is what `breakpoint(f, sig)` records.
    return bp.sig <: call_signature(meth)
end

# `breakpoint!` stays free of the signature so frame construction keeps a concrete
# call. The signature is written onto the states it just installed.
function restrict_breakpoint!(framecode::FrameCode, stmtidxs, @nospecialize(sig))
    for stmtidx in stmtidxs
        state = framecode.breakpoints[stmtidx]
        framecode.breakpoints[stmtidx] = BreakpointState(state.isactive, state.condition, sig)
    end
    return nothing
end

# `kwcall(::NamedTuple, f, args...)` is the method a keyword call actually enters.
function is_kwcall_method(scope::Method)
    uw = Base.unwrap_unionall(scope.sig)
    uw isa DataType || return false
    params = uw.parameters
    length(params) >= 3 || return false
    ft = Base.unwrap_unionall(params[1])
    return isa(ft, DataType) && isdefined(ft, :instance) && ft.instance === Core.kwcall
end

# Signature of the call the user wrote. A keyword method drops the `kwcall`
# and keyword-names arguments.
function call_signature(meth::Method)
    sig = meth.sig
    is_kwcall_method(meth) || return sig
    params = (Base.unwrap_unionall(sig)::DataType).parameters
    return Base.rewrap_unionall(Tuple{params[3:end]...}, sig)
end

"""
    breakpoint(f, [sig], [line], [condition])

Add a breakpoint to `f` with the specified argument types `sig`.
`sig` selects every method that can accept those types, and a call stops only
when its own argument types are a subtype of `sig`. A method that also accepts
other types does not stop for those calls.
If `sig` is not given, the breakpoint will apply to all methods of `f`.
If `f` is a method, the breakpoint will only apply to that method.
Optionally specify an absolute line number `line` in the source file; the default
is to break upon entry at the first line of the body.
Without `condition`, the breakpoint triggers every time it is encountered;
with `condition`, it triggers only when `condition` evaluates to `true`.
`condition` should be written in terms of the arguments and local variables of `f`.

Returns a `BreakpointSignature` (a subtype of `AbstractBreakpoint`) that can be
passed to [`enable`](@ref), [`disable`](@ref), [`remove`](@ref), and [`toggle`](@ref).

# Example
```julia
function radius2(x, y)
    return x^2 + y^2
end

breakpoint(radius2, Tuple{Int,Int}, :(y > x))
```
"""
function breakpoint(f::Union{Method, Callable}, sig=nothing, line::Integer=0, condition::Condition=nothing)
    if sig !== nothing && f isa Callable
        sig = Base.to_tuple_type(sig)
        # `Type{f}` rather than `Core.Typeof(f)`, which is `Core.TypeEgal{f}` on Julia 1.14+:
        # the signature only needs to match methods, and is shown to the user
        sig = Tuple{isa(f, Type) ? Type{f} : typeof(f), sig.parameters...}
    end
    bp = BreakpointSignature(f, sig, line, condition, Ref(true), BreakpointRef[])
    add_to_existing_framecodes(bp)
    idx = findfirst(bp2 -> same_location(bp, bp2), _breakpoints)
    if idx === nothing  # creating new
        push!(_breakpoints, bp)
    else  #Replace existing breakpoint
        old_bp = _breakpoints[idx]
        # Detach the replaced handle: its instances point at the same statement slots the
        # new breakpoint just (re)installed, so e.g. `disable(old_bp)` must not keep
        # controlling the replacement.
        empty!(old_bp.instances)
        _breakpoints[idx] = bp
        firehooks(remove, old_bp)
    end
    firehooks(breakpoint, bp)
    return bp
end
breakpoint(f::Union{Method, Callable}, sig, condition::Condition) = breakpoint(f, sig, 0, condition)
breakpoint(f::Union{Method, Callable}, line::Integer, condition::Condition=nothing) = breakpoint(f, nothing, line, condition)
breakpoint(f::Union{Method, Callable}, condition::Condition) = breakpoint(f, nothing, 0, condition)


"""
    breakpoint(file, line, [condition])

Set a breakpoint in `file` at `line`. The argument `file` can be a filename, a partial path or absolute path.
For example, `file = foo.jl` will match against all files with the name `foo.jl`,
`file = src/foo.jl` will match against all paths containing `src/foo.jl`, e.g. both `Foo/src/foo.jl` and `Bar/src/foo.jl`.
Absolute paths only match against the file with that exact absolute path.

Returns a `BreakpointFileLocation` (a subtype of `AbstractBreakpoint`) that can be
passed to [`enable`](@ref), [`disable`](@ref), [`remove`](@ref), and [`toggle`](@ref).
"""
function breakpoint(file::AbstractString, line::Integer, condition::Condition=nothing)
    file = normpath(file)
    apath = CodeTracking.maybe_fix_path(abspath(file))
    ispath(apath) && (apath = realpath(apath))
    bp = BreakpointFileLocation(file, apath, line, condition, Ref(true), BreakpointRef[])
    add_to_existing_framecodes(bp)
    idx = findfirst(bp2 -> same_location(bp, bp2), _breakpoints)
    if idx === nothing  # creating new
        push!(_breakpoints, bp)
    else  # replace existing breakpoint
        old_bp = _breakpoints[idx]
        empty!(old_bp.instances)  # see the note in the method-breakpoint path above
        _breakpoints[idx] = bp
        firehooks(remove, old_bp)
    end
    firehooks(breakpoint, bp)
    return bp
end

# Like `endswith`, but the match must begin at a path-component boundary, so that
# a breakpoint on "foo.jl" does not match "notfoo.jl".
function endswith_at_pathsep(filepath::AbstractString, path::AbstractString)
    endswith(filepath, path) || return false
    nprefix = ncodeunits(filepath) - ncodeunits(path)
    nprefix == 0 && return true
    return codeunit(filepath, nprefix) in (UInt8('/'), UInt8('\\'))
end

function add_breakpoint_if_match!(framecode::FrameCode, bp::BreakpointFileLocation)
    framecode_contains_file = false
    matching_file = nothing
    for file in framecode.unique_files
        filepath = CodeTracking.maybe_fix_path(String(file))
        if Base.samefile(bp.abspath, filepath) || endswith_at_pathsep(filepath, bp.path)
            framecode_contains_file = true
            matching_file = file
            break
        end
    end
    framecode_contains_file || return nothing

    stmtidxs = bp.line === 0 ? Int[1] : statementnumbers(framecode, bp.line, matching_file::Symbol)
    breakpoint!(framecode, stmtidxs, bp.condition, bp.enabled[])
    foreach(stmtidx -> push!(bp.instances, BreakpointRef(framecode, stmtidx)), stmtidxs)
    return
end

function shouldbreak(frame::Frame, pc::Int)
    bps = frame.framecode.breakpoints
    isassigned(bps, pc) || return false
    bp = bps[pc]
    bp.isactive || return false
    # `sig` chose the method; the call must match it too. A method `f(x)`
    # selected by `breakpoint(f, Tuple{String})` must not stop for `f(1)` (issue #369).
    bp.sig === nothing || call_matches_signature(frame, bp.sig) || return false
    return invokelatest(bp.condition, frame)::Bool
end

# Argument types of the call that entered `frame`, including `#self#`, or `nothing`
# when those slots are not the call (opaque closures, or a generated body whose
# `CodeInfo` belongs to a different method).
function argument_tuple_type(frame::Frame)
    scope = frame.framecode.scope
    scope isa Method || return nothing
    scope.is_for_opaque_closure && return nothing
    src = frame.framecode.src
    # A generated function may return another method's CodeInfo, whose `nargs`/`isva`
    # differ from the method (JuliaLang/julia#54341). The call type is then unreadable.
    @static if hasfield(Core.CodeInfo, :nargs); (Int(src.nargs) == Int(scope.nargs) && src.isva == scope.isva) || return nothing; end
    data = frame.framedata
    meth_nargs = Int(scope.nargs)
    1 <= meth_nargs <= length(data.locals) || return nothing
    isva = scope.isva
    nfixed = isva ? meth_nargs - 1 : meth_nargs
    # Keyword calls enter `kwcall(kws, f, args...)`. The breakpoint signature
    # is `(f, args...)`, so drop the `kwcall` and keyword-names slots.
    start = is_kwcall_method(scope) ? 3 : 1
    start <= nfixed || return nothing
    types = Vector{Type}(undef, nfixed - start + 1)
    for (j, i) in enumerate(start:nfixed)
        isassigned(data.locals, i) || return nothing
        types[j] = Core.Typeof(something(data.locals[i]))
    end
    if isva
        isassigned(data.locals, meth_nargs) || return nothing
        tail = something(data.locals[meth_nargs])
        tail isa Tuple || return nothing
        ntail = length(tail)
        nhead = length(types)
        alltypes = Vector{Type}(undef, nhead + ntail)
        copyto!(alltypes, types)
        for k in 1:ntail
            alltypes[nhead + k] = Core.Typeof(tail[k])
        end
        return Tuple{alltypes...}
    end
    return Tuple{types...}
end

function call_matches_signature(frame::Frame, @nospecialize(sig))
    argt = argument_tuple_type(frame)
    # Unrecognized layouts keep the previous behavior of stopping on the method.
    argt === nothing && return true
    return argt <: sig
end

function prepare_slotfunction(framecode::FrameCode, body::Union{Symbol,Expr})
    framename, dataname = gensym("frame"), gensym("data")
    assignments = Expr[:($dataname = $framename.framedata)]
    default = Unassigned()
    for slotname in unique(framecode.src.slotnames)
        slotname === Symbol("#self#") && continue
        list = framecode.slotnamelists[slotname]
        if length(list) == 1
            maxexpr = :($dataname.last_reference[$(list[1])] > 0 ? $(list[1]) : 0)
        else
            maxcounter, maxidx = gensym("maxcounter"), gensym("maxidx")
            maxexpr = quote
                begin
                    $maxcounter, $maxidx = 0, 0
                    for l in $list
                        counter = $dataname.last_reference[l]
                        if counter > $maxcounter
                            $maxcounter, $maxidx = counter, l
                        end
                    end
                    $maxidx
                end
            end
        end
        maxexsym = gensym("slotid")
        push!(assignments, :($maxexsym = $maxexpr))
        push!(assignments, :($slotname = $maxexsym > 0 ? something($dataname.locals[$maxexsym]) : $default))
    end
    scope = framecode.scope
    if isa(scope, Method)
        syms = sparam_syms(scope)
        for i = 1:length(syms)
            # A static parameter can be unbound (e.g. declared but unused); guard the read
            # so conditions that don't reference it still work.
            push!(assignments, Expr(:(=), syms[i],
                :(isassigned($dataname.sparams, $i) ? $dataname.sparams[$i] : $default)))
        end
    end
    funcname = isa(scope, Method) ? gensym("slotfunction") : gensym(Symbol(scope, "_slotfunction"))
    return Expr(:function, Expr(:call, funcname, framename), Expr(:block, assignments..., body))
end

_unpack(condition) = isa(condition, Expr) ? (Main, condition) : condition

## The fundamental implementations of breakpoint-setting
function breakpoint!(framecode::FrameCode, pc, condition::Condition=nothing, enabled::Bool=true)
    stmtidx = pc
    if condition === nothing
        framecode.breakpoints[stmtidx] = BreakpointState(enabled)
    else
        mod, cond = _unpack(condition)
        fex = prepare_slotfunction(framecode, cond)
        framecode.breakpoints[stmtidx] = BreakpointState(enabled, Core.eval(mod, fex)::Function)
    end
end
breakpoint!(framecode::FrameCode, pcs::AbstractArray, condition::Condition=nothing, enabled::Bool=true) =
    foreach(pc -> breakpoint!(framecode, pc, condition, enabled), pcs)
breakpoint!(frame::Frame, pc=frame.pc, condition::Condition=nothing) =
    breakpoint!(frame.framecode, pc, condition)

function update_states!(bp::AbstractBreakpoint)
    foreach(bpref -> update_state!(bpref, bp.enabled[]), bp.instances::Vector{BreakpointRef})
    firehooks(update_states!, bp)
end
update_state!(bp::BreakpointRef, v::Bool) = bp[] = v

"""
    enable(bp::AbstractBreakpoint)

Enable breakpoint `bp`.
"""
enable(bp::AbstractBreakpoint) = (bp.enabled[] = true; update_states!(bp))
enable(bp::BreakpointRef) = update_state!(bp, true)


"""
    disable(bp::AbstractBreakpoint)

Disable breakpoint `bp`. Disabled breakpoints can be re-enabled with [`enable`](@ref).
"""
disable(bp::AbstractBreakpoint) = (bp.enabled[] = false; update_states!(bp))
disable(bp::BreakpointRef) = update_state!(bp, false)

"""
    remove(bp::AbstractBreakpoint)

Remove (delete) breakpoint `bp`. Removed breakpoints cannot be re-enabled.
"""
function remove(bp::AbstractBreakpoint)
    idx = findfirst(isequal(bp), _breakpoints)
    if idx !== nothing
        bp = _breakpoints[idx]
        deleteat!(_breakpoints, idx)
        firehooks(remove, bp)
    end
    foreach(remove, bp.instances)
end
function remove(bp::BreakpointRef)
    bp.framecode.breakpoints[bp.stmtidx] = BreakpointState(false, falsecondition)
    return nothing
end

"""
    toggle(bp::AbstractBreakpoint)

Toggle breakpoint `bp`.
"""
toggle(bp::AbstractBreakpoint) = (bp.enabled[] = !bp.enabled[]; update_states!(bp))
toggle(bp::BreakpointRef) = update_state!(bp, !bp[].isactive)

"""
    enable()

Enable all breakpoints.
"""
enable() = foreach(enable, _breakpoints)

"""
    disable()

Disable all breakpoints.
"""
disable() = foreach(disable, _breakpoints)

"""
    remove()

Remove all breakpoints.
"""
function remove()
    # Iterate over a copy: `remove(bp)` deletes from `_breakpoints` (and fires the
    # `remove` hooks, which the previous `empty!`-based implementation skipped).
    for bp in copy(_breakpoints)
        remove(bp)
    end
end

"""
    break_on(states...)

Turn on automatic breakpoints when any of the conditions described in `states` occurs.
The supported states are:

- `:error`: trigger a breakpoint any time an uncaught exception is thrown
- `:throw` : trigger a breakpoint any time a throw is executed (even if it will eventually be caught)
"""
function break_on(states::Vararg{Symbol})
    for state in states
        if state === :error
            break_on_error[] = true
        elseif state === :throw
            break_on_throw[] = true
        else
            throw(ArgumentError(string("unsupported state :", state)))
        end
    end
end

"""
    break_off(states...)

Turn off automatic breakpoints when any of the conditions described in `states` occurs.
See [`break_on`](@ref) for a description of valid states.
"""
function break_off(states::Vararg{Symbol})
    for state in states
        if state === :error
            break_on_error[] = false
        elseif state === :throw
            break_on_throw[] = false
        else
            throw(ArgumentError(string("unsupported state :", state)))
        end
    end
end


"""
    @breakpoint f(args...) condition=nothing
    @breakpoint f(args...) line condition=nothing

Break upon entry, or at the specified line number, in the method called by `f(args...)`.
Optionally supply a condition expressed in terms of the arguments and internal variables
of the method.
If `line` is supplied, it must be a literal integer.

# Example

Suppose a method `mysum` is defined as follows, where the numbers to the left are the line
number in the file:

```
12 function mysum(A)
13     s = zero(eltype(A))
14     for a in A
15         s += a
16     end
17     return s
18 end
```

Then

```
@breakpoint mysum(A) 15 s>10
```

would cause execution of the loop to break whenever `s>10`.
"""
macro breakpoint(call_expr, args...)
    whichexpr = InteractiveUtils.gen_call_with_extracted_types(__module__, :which, call_expr)
    haveline, line, condition = false, 0, nothing
    while !isempty(args)
        arg = first(args)
        if isa(arg, Integer)
            haveline, line = true, arg
        else
            condition = arg
        end
        args = Base.tail(args)
    end
    # Pair the condition with the macro caller's module so it is evaluated with
    # that module's bindings (see `_unpack`), not in `Main`.
    condexpr = condition === nothing ? nothing :
        Expr(:tuple, __module__, esc(Expr(:quote, condition)))
    if haveline
        return quote
            local method = $whichexpr
            $breakpoint(method, $line, $condexpr)
        end
    else
        return quote
            local method = $whichexpr
            $breakpoint(method, $condexpr)
        end
    end
end

struct BreakPointMarker end
const __BREAK_POINT_MARKER__ = BreakPointMarker()

"""
    @bp

Insert a breakpoint at a specific line in the source code by placing this macro
directly in the function body. When the function is executed under the
interpreter (e.g., via [`@interpret`](@ref) or a debugger), execution pauses at
the `@bp` line.

# Example

```jldoctest
julia> function f_with_bp(x)
           @bp
           return 2x
       end
f_with_bp (generic function with 1 method)

julia> frame, bp = @interpret f_with_bp(3);

julia> bp isa BreakpointRef
true
```
"""
macro bp()
    return :(__BREAK_POINT_MARKER__)
end
