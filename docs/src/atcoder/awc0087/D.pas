program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #default #sort
uses
	generics.collections,
	generics.defaults;
var
	n, k, i, shelf: int32;
	b: boolean;
	ans: int64;
	x: array [boolean] of tlist<int32>;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);
	randomize;

	readln(n, k);

	for b in boolean do x[b] := tlist<int32>.create;

	for i := 1 to n do begin
		read(shelf);
		b := shelf > 0;
		x[b].add(abs(shelf));
		x[b].exchange(x[b].count - 1, random(x[b].count));
	end;
	readln;

	ans := 0;
	for b in boolean do begin
		x[b].sort;

		i := x[b].count - 1;
		while i >= 0 do begin
			inc(ans, x[b][i]);
			dec(i, k);
		end;

		x[b].free;
	end;

	writeln(2 * ans);
end.
