program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
// #permutation #inverse
const
	NN = 500 * 1000;
var
	n, q, i, j, tp, x, y, px, py: int32;
	inv: boolean;
	p, p1: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, q);

	for i := 1 to n do begin
		read(p[i]);
		p1[p[i]] := i;
	end;
	readln;
	inv := false;

	for j := 1 to q do begin
		read(tp);
		case tp of

			1: begin
				read(x, y);
				if inv then begin

					px := p1[x];
					py := p1[y];
					p1[x] := py;
					p1[y] := px;
					p[py] := x;
					p[px] := y;

				end else begin

					px := p[x];
					py := p[y];
					p[x] := py;
					p[y] := px;
					p1[py] := x;
					p1[px] := y;

				end;
			end;

			2: inv := not inv;

		end;
		readln;
	end;

	if inv then begin
		for i := 1 to n-1 do write(p1[i], ' ');
		writeln(p1[n]);
	end else begin
		for i := 1 to n-1 do write(p[i], ' ');
		writeln(p[n]);
	end;
end.
