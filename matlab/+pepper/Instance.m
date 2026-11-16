classdef Instance < pepper.InstanceRoutines
    %pepper.Instance  A PEPPER instance: the loaded kernels.
    %
    %   spice = pepper.Instance()                 binary kernels read from their files
    %   spice = pepper.Instance('InMemory', true) binary kernels read whole into memory
    %
    %   spice.furnsh(files)   load kernels (char, char matrix, cellstr or string array)
    %   ctx = spice.newContext()   a context to query the kernels through
    %
    %   The other methods (unload, kclear, ldpool, boddef, ...) are PEPPER's
    %   routines that change the kernels (pepper.InstanceRoutines, generated).
    %   Kernel changes must not run while a context is querying. Each instance
    %   is independent of the others and of the default instance used by the
    %   cspice_* functions.
    %
    %   See also pepper.Context, pepper.InstanceRoutines.

    methods
        function obj = Instance(opts)
            arguments
                opts.InMemory (1,1) logical = false
            end
            obj.Handle = pepper_mex('new_instance', double(opts.InMemory));
        end

        function furnsh(obj, files, opts)
            %FURNSH  Load kernels. InMemory overrides the instance's setting.
            arguments
                obj
                files {mustBeText}
                opts.InMemory logical {mustBeScalarOrEmpty} = logical.empty
            end
            in_memory = -1;
            if ~isempty(opts.InMemory), in_memory = double(opts.InMemory); end
            pepper_mex('furnsh', obj.Handle, convertStringsToChars(files), in_memory);
        end

        function ctx = newContext(obj)
            %NEWCONTEXT  A new context querying this instance.
            ctx = pepper.Context(obj);
        end

        function delete(obj)
            % Frees the instance and its contexts.
            if obj.Handle ~= 0
                pepper_mex('free_instance', obj.Handle);
            end
        end
    end
end
