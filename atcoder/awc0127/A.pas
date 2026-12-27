program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, i, k, s, c: int32;
	x: int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k);

	x := 0;
	c := 0;
	for i := 1 to n do begin
		read(s);
		if s >= k then begin
			inc(x, s);
			inc(c);
		end;
	end;
	readln;

	if c = 0 then
		writeln(-1)
	else
		writeln(x/c:0:6);
end.
