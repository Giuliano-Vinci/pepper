function values = cspice_bodvrd(bodynm, item, maxn)
%CSPICE_BODVRD  Values of a body constant from the kernel pool (MICE-compatible), nx1.
%   Signals SPICE(ARRAYTOOSMALL) when the constant has more than maxn values.
[bodynm, item] = convertStringsToChars(bodynm, item);
values = pepper_mex('body_values_by_name', uint64(0), bodynm, item);
if numel(values) > maxn
    error('SPICE:ARRAYTOOSMALL', ['SPICE(ARRAYTOOSMALL): The data array associated with ' ...
          'variable %s %s has dimension %d, which is larger than the available space %d ' ...
          'in the output array.'], bodynm, item, numel(values), maxn);
end
end
