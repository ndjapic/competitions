program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, i, l, r, a: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, l, r);

	for i := 1 to n do begin
		read(a);
		if a < l then
			a := l
		else if a > r then
			a := r;
		write(a);
		if i < n then write(' ');
	end;
	readln;
	writeln;
end.
