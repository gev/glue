import 'package:glue/src/eval.dart';
import 'package:glue/src/ir.dart';
import 'package:glue/src/lib/types/value.dart';

final Ir difference = IrNativeFunc(differenceImpl);

Eval<Ir> differenceImpl(Ir t) => binary(Difference.new, t);
