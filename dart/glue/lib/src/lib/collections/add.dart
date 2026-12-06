import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir add = IrNativeFunc(addImpl);

Eval<Ir> addImpl(Ir collection) => Eval.pure(IrNativeFunc(addWith(collection)));

Eval<Ir> Function(Ir) addWith(Ir collection) =>
    (Ir key) => withSet(collection, (s) => Eval.pure(wrapSet(s.add(key))));
