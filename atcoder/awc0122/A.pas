program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 200 * 1000;
var
	n, m, i, a, b, ans: int32;
	knows: array [0 .. NN] of boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	for a := 1 to n-1 do knows[a] := false;
	knows[0] := true;
	ans := 1;

	for i := 1 to m do begin
		readln(a, b);
		if knows[a] and not knows[b] then begin
			knows[b] := true;
			inc(ans);
		end;
	end;

	writeln(ans);
end.
