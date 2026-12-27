program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	generics.collections;
var
	q, i, v, id: int32;
	s: string;
	acc: tdictionary<string, int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(q);
	acc := tdictionary<string, int32>.create;

	v := 0;
	for i := 1 to q do begin
		readln(s);
		if not acc.trygetvalue(s, id) then begin
			inc(v);
			id := v;
			acc.addorsetvalue(s, v);
		end;
		writeln(id)
	end;

	acc.free;
end.
