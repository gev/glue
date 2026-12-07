import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir contains = IrNativeFunc(containsImpl);

Eval<Ir> containsImpl(Ir key) => Eval.pure(IrNativeFunc(containsWith(key)));

Eval<Ir> Function(Ir) containsWith(Ir key) =>
    (Ir collection) => shared(
      collection,
      (m) => Eval.pure(IrBool(m.containsKey(key))),
      (s) => Eval.pure(IrBool(s.contains(key))),
    );
