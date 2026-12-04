% -*- matlab-ts -*-

function HG = electric_indent_matrix_nonnumeric(s)
    HG = [ s.a.x,  s.a.y; ...
          s.bb.x, s.bb.y];
end
