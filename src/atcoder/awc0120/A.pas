program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
var
	n, k, i, j, m, s, c: int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k);

	for i := 1 to n do begin
		c := 0;
		read(m);

		for j := 1 to m do begin
			read(s);
			if s >= k then inc(c);
		end;
		readln;

		writeln(c);
	end;
end.
