classdef Context < pepper.ContextRoutines
    %pepper.Context  Queries of a PEPPER instance's kernels.
    %
    %   ctx = pepper.Context(spice)   (or spice.newContext())
    %
    %   The methods are PEPPER's routines (pepper.ContextRoutines, generated):
    %   SPICELIB's names; where MICE has the routine, MICE's arguments and
    %   results (cspice_ prefix dropped), vectorized as MICE is:
    %
    %   et     = ctx.str2et(timstr)                       1xN
    %   [starg, lt] = ctx.spkezr(targ, et, ref, abcorr, obs)   6xN, 1xN
    %   rotate = ctx.pxform(from, to, et)                 3x3xN
    %   values = ctx.bodvrd(bodynm, item)                 all the values, nx1
    %
    %   A context keeps its instance alive. Errors are raised as MATLAB
    %   errors with identifier SPICE:<NAME>.
    %
    %   See also pepper.Instance, pepper.ContextRoutines.

    properties (SetAccess = private)
        Instance  % the pepper.Instance it queries
    end

    methods
        function obj = Context(spice)
            arguments
                spice (1,1) pepper.Instance
            end
            obj.Instance = spice;
            obj.Handle = pepper_mex('new_context', spice.Handle);
        end

        function values = bodvrd(obj, bodynm, item)
            %BODVRD  All the values of a body constant from the kernel pool, nx1.
            values = obj.body_values_by_name(bodynm, item);
        end

        function delete(obj)
            if obj.Handle ~= 0
                pepper_mex('free_context', obj.Handle);
            end
        end
    end
end
