import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir elements = IrNativeFunc(elementsImpl);

Eval<Ir> elementsImpl(Ir collection) =>
    withSet(collection, (s) => Eval.pure(IrList(s.toList())));
