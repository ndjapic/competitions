program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 300 * 1000;
var
	n, m, i, x, ans: int32;
	empty: array [1 .. NN] of boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	for x := 1 to n do empty[x] := true;

	ans := 0;
	for i := 1 to m do begin
		read(x);
		if not empty[x] and (x < n) then inc(x);
		if empty[x] then begin
			empty[x] := false;
			inc(ans);
		end;
	end;
	readln;

	writeln(ans);
end.
