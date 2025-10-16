import { error } from "console";
import { promises } from "fs";

//Q1
export function all<T>(promises : Array<Promise<T>>) : Promise<Array<T>> {

  return new Promise<T[]>( (resolve, reject) => {
    let results: T[] = [];
    let completed = 0;
    promises.forEach((promise, index) => { //for each promise we check if fulfilled or rejected and if all have fulfilled we resolve the promise
      promise.then(value =>{
        results[index] = value;
        completed++;
        if (completed === promises.length) {
          resolve(results);
        }
      })
      .catch(error => {
        reject(error);
      });
    });
    
  });
}

  
// Q2
export function* Fib1() {
	let a: number = 1;
  let b: number = 1;
  yield a;
  yield b;
  while( true){
    let next : number = a+b;
    yield next;
    a = b
    b = next;
  }
}


export function* Fib2() {
  let n: number = 1;
  let fn: number = 1;
  while (true){
    const sqrt5 = Math.sqrt(5);
    const x = (1 + sqrt5) / 2;
    const y = (1 - sqrt5) / 2;
    fn = (Math.pow(x, n) - Math.pow(y, n)) / sqrt5;
    yield Math.round(fn);
    n++;
  }
}

  

