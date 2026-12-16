root: let
  visit = v:
    let t = builtins.tryEval v;
    in if !t.success then null
       else if builtins.isAttrs v && v.type or null != "derivation"
       then builtins.mapAttrs
         (name: value:
           if builtins.match "[A-Za-z_][A-Za-z0-9_+-]*" name == null
           then null else visit value)
         v
       else v;
in visit root
