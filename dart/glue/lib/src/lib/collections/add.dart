import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir add = IrNativeFunc(addImpl);

Eval<Ir> addImpl(Ir key) => Eval.pure(IrNativeFunc(addWith(key)));

Eval<Ir> Function(Ir) addWith(Ir key) =>
    (Ir collection) =>
        withSetOrVoid(collection, (s) => Eval.pure(wrapSet(s.add(key))));
