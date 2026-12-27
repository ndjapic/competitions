program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #WA #ncr #binomial #coefficient #pascal #triangle
const
	NN = 31;
var
	n, i, j: int8;
	a: array [0 .. NN, 0 .. NN] of int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n);

	a[0][0] := 0;
	a[0][1] := 0;
	for i := 0 to n-1 do begin
		a[i][i+1] := 1;
		for j := 1 to i+1 do begin
			write(a[i][j], ' ');
			a[i][j] := a[i-1][j-1] + a[i-1][j];
		end;
		writeln;
	end;
end.
