function out = pycall(fname, positional, varargin)
%PYCALL Call a function of the Python package finitization and convert the result.
%   OUT = PYCALL(FNAME, POSITIONAL, NAME1, VALUE1, ...) calls
%   finitization.matlab_bridge.call(FNAME, POSITIONAL, {NAME1: VALUE1, ...})
%   in Python. The Python package in turn calls the R package, so no
%   computation is done in MATLAB. Results are returned as a MATLAB table
%   (pmf, cdf), a double column vector (quantiles, random draws, MFPS), a
%   char row vector (symbolic densities) or [] (set_seed).
%
%   R warnings are re-issued as MATLAB warnings with identifier
%   'finitization:RWarning'; R errors become MATLAB errors with identifier
%   'finitization:RError'.

if mod(numel(varargin), 2) ~= 0
    error('finitization:args', ...
        'Optional arguments must be given as name-value pairs.');
end

bridge = loadBridge();

args = cell(1, numel(positional));
for i = 1:numel(positional)
    args{i} = toPy(positional{i});
end
kwcell = cell(1, numel(varargin));
for i = 1:2:numel(varargin)
    name = varargin{i};
    if ~(ischar(name) || (isstring(name) && isscalar(name)))
        error('finitization:args', 'Argument names must be text.');
    end
    % Accept the R spelling (lower.tail) as well as the Python one (lower_tail).
    name = strrep(char(name), '.', '_');
    kwcell{i} = name;
    kwcell{i + 1} = toPy(varargin{i + 1});
end
if isempty(kwcell)
    kw = py.dict();
else
    kw = py.dict(pyargs(kwcell{:}));
end

try
    res = bridge.call(fname, py.list(args), kw);
catch err
    throwAsFinitizationError(err);
end

warns = cell(res.get('warnings'));
for i = 1:numel(warns)
    warning('finitization:RWarning', '%s', char(warns{i}));
end

kind = char(res.get('kind'));
switch kind
    case 'table'
        cols = cellfun(@char, cell(res.get('columns')), 'UniformOutput', false);
        data = cell(res.get('data'));
        vars = cellfun(@(d) double(d).', data, 'UniformOutput', false);
        out = table(vars{:}, 'VariableNames', cols);
    case 'array'
        out = double(res.get('data')).';
    case 'text'
        out = char(res.get('data'));
    otherwise
        out = [];
end
end


function bridge = loadBridge()
% Import the Python module (Python caches it, so this is cheap). It is not
% kept in a persistent variable because the Python process can be restarted
% with terminate(pyenv) when ExecutionMode is OutOfProcess.
try
    bridge = py.importlib.import_module('finitization.matlab_bridge');
catch err
    error('finitization:python', ...
        ['Could not import the Python package ''finitization''.\n' ...
         'Install it in the Python environment selected by pyenv, e.g.\n' ...
         '  pip install "git+https://github.com/bogdanoancea/finitization.git#subdirectory=python"\n' ...
         'and make sure R and the R package finitization are installed.\n' ...
         'If R is installed but not found, set R_HOME first, e.g.\n' ...
         '  setenv(''R_HOME'', ''/Library/Frameworks/R.framework/Resources'')\n' ...
         'Python reported: %s'], err.message);
end
end


function p = toPy(x)
% MATLAB value -> Python value understood by the Python API.
if isempty(x) && ~ischar(x) && ~isstring(x)
    p = py.None;
elseif islogical(x) && isscalar(x)
    p = py.bool(x);
elseif isnumeric(x) && isscalar(x)
    p = double(x);
elseif isnumeric(x) || islogical(x)
    if ~isvector(x)
        error('finitization:args', 'Expected a scalar or a vector.');
    end
    p = py.list(num2cell(double(x(:).')));
elseif ischar(x) || (isstring(x) && isscalar(x))
    p = char(x);
else
    error('finitization:args', 'Unsupported argument of class %s.', class(x));
end
end


function throwAsFinitizationError(err)
% Turn a Python exception into a MATLAB error with the R message.
msg = regexprep(err.message, '^Python Error:\s*(\w+(Error|Exception):\s*)?', '');
if isa(err, 'matlab.exception.PyException')
    try
        parts = cell(err.ExceptionObject);   % {type, value, traceback}
        msg = char(py.str(parts{2}));
    catch
    end
end
error('finitization:RError', '%s', msg);
end
