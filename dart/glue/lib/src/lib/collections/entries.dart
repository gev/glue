import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/collections/value.dart';

final Ir entries = IrNativeFunc(entriesImpl);

Eval<Ir> entriesImpl(Ir collection) => withMap(
  collection,
  (m) => Eval.pure(
    IrList(m.entries.map((entry) => IrList([entry.key, entry.value])).toList()),
  ),
);
