program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
var
	n, i, j, k, a: int8;
	p: array [0 .. 4] of int8;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	for j := 0 to 4 do p[j] := 0;

	for i := 1 to n do begin
		p[0] := 1;
		read(a);

		for j := 3 downto 0 do begin
			k := min(4, j+a);
			inc(p[k], p[j]);
			p[j] := 0;
		end;
	end;

	writeln(p[4]);
end.
